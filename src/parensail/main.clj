(ns parensail.main
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.capabilities :as capabilities]
            [parensail.config :as config]
            [parensail.mcp :as mcp]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl]
            [parensail.review :as review]
            [parensail.sandbox :as sandbox]
            [parensail.terminal :as term]))

(def ^:private usage
  "Usage: parensail [options] [PROMPT]
       parensail --models | --repl | --eval FORM

  --config FILE     Read trusted EDN settings (default ~/.config/parensail/config.edn)
  --provider NAME   Use a profile from :providers
  --model ID        Select a model
  --effort LEVEL    Set reasoning effort
  --yes             Approve sandboxed cells only. Host actions still ask.
  --verbose         Print full sandboxed cells and results instead of previews.
  --models          List model IDs
  --repl            Open the sandboxed Clojure REPL without a model
  --eval FORM       Evaluate a Clojure cell and exit

Session: /model ID, /models, /repl FORM, /tools, /help, /quit.
Enter submits. Alt+Enter inserts a newline. Up/down recall this session's history.
Ctrl+C clears the draft or stops work. Ctrl+D on an empty line exits.
Piped text is one prompt, never an approval. Host requests require a terminal.

For a single endpoint, set PARENSAIL_BASE_URL (include the API version path),
PARENSAIL_MODEL and optionally PARENSAIL_API_KEY and PARENSAIL_PROTOCOL.
Protocols: openai-chat (default), openai-responses, anthropic-messages.

Example config.edn:
{:provider :local :model \"model-id\"
 :providers {:local {:protocol :openai-chat :base-url \"http://localhost:8000/v1\"}}
 :web true :commands true :agents true}

A profile can set :api-key-env to the name of a credential variable.
Add :mcp {:name {:command \"...\" :args [...]}} for stdio or
:mcp {:name {:url \"https://example.org/mcp\" :token-env \"TOKEN\"}} for HTTP.
An optional :init-file names a Clojure prelude next to config.edn. It runs in the sandbox.")

(defn- parse [args]
  (loop [[arg value & more :as args] args, opts {}]
    (case arg
      nil opts
      ("--help" "-h") {:action :help}
      ("--models" "--repl") (recur (next args) (assoc opts :action (keyword (subs arg 2))))
      ("--yes" "--verbose") (recur (next args) (assoc opts (keyword (subs arg 2)) true))
      ("--config" "--provider" "--model" "--effort" "--eval")
      (do (when (or (str/blank? value) (str/starts-with? value "--"))
            (throw (ex-info (str "Expected a value after " arg) {})))
          (recur more (assoc opts (keyword (subs arg 2)) value)))
      (if (str/starts-with? arg "-")
        (throw (ex-info (str "Unknown option: " arg) {}))
        (assoc opts :prompt (str/join " " args))))))

(defn- preview [text full?]
  (if (or full? (<= (count text) 180)) text
      (str (subs text 0 180) "… [" (count text) " chars]")))

(defn- detail! [ui label text]
  (term/message! ui (str "  " label "  " (str/replace text "\n" "\n  │ "))))

(defn- approve [ui denied? action]
  (when-not @denied?
    (detail! ui "Host request" (pr-str action))
    (if (term/confirm! ui "Allow this host request?")
      (do (term/status! ui "Running host request") true)
      (do (vreset! denied? true) false))))

(defn- cell [{:keys [worker ui denied?]} code]
  (vreset! denied? false)
  (term/status! ui "Running Clojure")
  (try
    (repl/evaluate worker code)
    ;; The worker may still be writing the cancelled cell's reply. A fresh
    ;; worker is required before we can safely read another result.
    (catch InterruptedException e
      (throw (ex-info "Evaluation stopped. REPL bindings cleared; file changes may remain."
                      {:reset-worker true} e)))))

(defn- evaluate [{:keys [ui yes verbose denied?] :as session} code]
  (detail! ui "Clojure" (preview code (or verbose (not yes))))
  (when-not (or yes (term/confirm! ui "Run this cell?"))
    (throw (ex-info (if ui "Cell declined. Turn stopped."
                        "Cell requires approval. Run in a terminal or use --yes for sandboxed cells.")
                    {:declined true})))
  (let [result (cell session code)]
    (when @denied?
      (throw (ex-info "Host request declined. Turn stopped." {:declined true})))
    (detail! ui "Result" (preview result verbose))
    result))

(defn- list-models [connection ui]
  (term/status! ui "Listing models")
  (let [models (provider/models connection)]
    (term/finish! ui)
    (doseq [model models] (println (term/display model)))))

(defn- submit [{:keys [ui operations helpers model connection action history] :as session} input]
  (cond
    (= input "/help") (println usage)
    (= input "/tools") (do (doseq [op (vals operations)] (println (term/display (:usage op))))
                           (when helpers (println (term/display helpers))))
    (= action :repl) (let [result (cell session input)]
                       (term/finish! ui)
                       (println (term/display result)))
    (= input "/models") (list-models connection ui)
    (= input "/model") (term/message! ui (str "Current model: " model ". Switch with /model ID."))
    (re-matches #"/model \S+" input)
    (let [id (subs input 7)]
      (term/message! ui (str "Model: " id))
      (assoc session :model id))
    (= input "/repl") (term/message! ui "Use /repl FORM to evaluate a cell without the model.")
    (str/starts-with? input "/repl ") (detail! ui "Result" (cell session (subs input 6)))
    :else (let [prompt (if (:restarted? session)
                         (str "[REPL restarted after cancellation. Previous bindings are gone; inspect files for partial changes.]\n" input)
                         input)]
            (assoc session :history (agent/turn session history prompt) :restarted? false))))

(defn- interact [{:keys [ui workspace model action prompt eval yes] :as session}]
  (let [session (assoc session :evaluate (partial evaluate session)
                       :on-request #(term/status! ui "Thinking")
                       :emit #(term/emit! ui (not prompt) %))]
    (cond
      eval (println (term/display (term/working ui #(repl/run! (:worker session) "eval" eval))))
      prompt (do (term/working ui #(agent/turn session (agent/initial-history session) prompt)) (println))
      :else
      (do
        (when-not (:history session) (term/intro! ui workspace model (= action :repl) yes))
        (loop [state (assoc session :history (or (:history session) (agent/initial-history session))
                            :on-stop #(term/message! ui "Stopped.")
                            :on-model-error #(term/message! ui (str "Model error: " %)))]
          (let [input (term/prompt! ui (= action :repl))]
            (cond
              (or (nil? input) (= input "/quit")) nil
              (str/blank? input) (recur state)
              :else
              (let [next-state (try
                                 (term/working ui #(submit state input))
                                 (catch InterruptedException _ (term/message! ui "Stopped."))
                                 (catch clojure.lang.ExceptionInfo e
                                   (term/message! ui (ex-message e))
                                   (when (:reset-worker (ex-data e))
                                     (assoc (select-keys state [:model :history]) :restarted? true))))]
                (if (and (:restarted? next-state) (not (:worker next-state)))
                  next-state
                  (recur (or next-state state)))))))))))

(defn- run-session [{:keys [ui workspace connection agents init] :as settings}]
  (with-open [clients (mcp/open-session (:mcp settings))]
    (let [jobs (atom {})
          denied? (volatile! false)
          session (assoc settings :clients clients :denied? denied? :approve (partial approve ui denied?))
          operations (cond-> (capabilities/operations session)
                       (and agents connection) (into (review/operations session jobs)))]
      (try
        (loop [resume nil]
          (when-let [next-session
                     (with-open [worker (repl/start workspace {:operations operations})]
                       (interact (merge session resume
                                        {:worker worker :operations operations
                                         :helpers (when init (not-empty (repl/run! worker "init" init)))})))]
            (recur next-session)))
        (finally (run! future-cancel (vals @jobs)))))))

(defn- run [{:keys [action eval prompt] :as opts}]
  (when (> (count (filter some? [action eval prompt])) 1)
    (throw (ex-info "Use just one of PROMPT, --eval, --repl or --models." {})))
  (let [env #(System/getenv %)
        settings (config/settings (config/read-config (:config opts)) opts env)
        direct? (or eval (= action :repl))
        connection (when-not direct? (provider/connect (config/connection-options settings env)))]
    (cond
      (= action :models) (list-models connection nil)
      (and (not direct?) (str/blank? (:model settings)))
      (throw (ex-info "Choose --model ID or PARENSAIL_MODEL. Use --models to list IDs." {}))
      :else
      (let [settings (assoc (merge settings opts)
                            :workspace (sandbox/workspace (System/getProperty "parensail.workspace" "."))
                            :connection connection)]
        (if (some-> (System/console) .isTerminal)
          (with-open [ui (term/open)] (run-session (assoc settings :ui ui)))
          (if (or prompt direct?)
            (run-session settings)
            (let [text (slurp *in*)]
              (when-not (str/blank? text) (run-session (assoc settings :prompt text))))))))))

(defn -main [& args]
  (try
    (let [opts (parse args)]
      (if (= :help (:action opts)) (println usage) (run opts)))
    (catch InterruptedException _
      (binding [*out* *err*] (println "Stopped."))
      (System/exit 130))
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (term/display (or (ex-message e) (.getSimpleName (class e))))))
      (System/exit 1))
    (finally (shutdown-agents))))
