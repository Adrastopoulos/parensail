(ns parensail.main
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.capabilities :as capabilities]
            [parensail.config :as config]
            [parensail.mcp :as mcp]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl]
            [parensail.review :as review]
            [parensail.sandbox :as sandbox]))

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

(defn- display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defn- ask [prompt]
  (binding [*out* *err*] (print prompt) (flush))
  (read-line))

(defn- approve [action]
  (binding [*out* *err*] (println "\nHost request:" (display (pr-str action))))
  (= "y" (ask "Allow this request? [y/N] ")))

(defn- preview [text full?]
  (display (if (or full? (<= (count text) 180)) text
               (str (subs text 0 180) "… [" (count text) " chars]"))))

(defn- evaluate [worker {:keys [yes verbose]} code]
  (binding [*out* *err*] (println "\nrepl>" (preview code (or verbose (not yes)))))
  (when-not (or yes (= "y" (ask "Run this cell? [y/N] ")))
    (throw (ex-info "Execution declined." {:declined true})))
  (let [result (repl/evaluate worker code)]
    (binding [*out* *err*] (println (preview result verbose)))
    result))

(defn- list-models [connection]
  (doseq [model (provider/models connection)] (println (display model))))

(defn- interact [{:keys [connection operations model action prompt eval] :as session} worker]
  (let [direct? (= action :repl)
        session (if prompt session
                    (assoc session :on-model-error
                           #(binding [*out* *err*] (println "Model error:" (display %)))))
        cell #(println (display (repl/evaluate worker %)))]
    (if eval
      (println (display (repl/run! worker "eval" eval)))
      (loop [history (agent/initial-history session), model model]
        (let [input (or prompt (ask (if direct? "user=> " (str (display model) "> "))))]
          (cond
            (or (nil? input) (and (not prompt) (= input "/quit"))) nil
            (str/blank? input) (when-not prompt (recur history model))
            (and (not prompt) (= input "/help")) (do (println usage) (recur history model))
            (and (not prompt) (= input "/tools"))
            (do (doseq [op (vals operations)] (println (display (:usage op))))
                (when-let [helpers (:helpers session)] (println (display helpers)))
                (recur history model))
            direct? (do (cell input) (recur history model))
            (and (not prompt) (= input "/models"))
            (do (list-models connection) (recur history model))
            (and (not prompt) (re-matches #"/model \S+" input))
            (recur history (subs input 7))
            (and (not prompt) (str/starts-with? input "/repl "))
            (do (cell (subs input 6)) (recur history model))
            :else
            (let [updated (try
                            (agent/turn (assoc session :model model) history input)
                            (catch clojure.lang.ExceptionInfo e
                              (if (and (not prompt) (:declined (ex-data e)))
                                (do (println (ex-message e)) history)
                                (throw e))))]
              (println)
              (when-not prompt (recur updated model)))))))))

(defn- run-session [{:keys [workspace connection agents init] :as settings}]
  (with-open [clients (mcp/open-session (:mcp settings))]
    (let [jobs (atom {})
          session (assoc settings :clients clients :approve approve)
          operations (cond-> (capabilities/operations session)
                       (and agents connection) (into (review/operations session jobs)))]
      (try
        (with-open [worker (repl/start workspace {:operations operations})]
          (interact (assoc session :helpers (when init (not-empty (repl/run! worker "init" init)))
                           :evaluate (partial evaluate worker settings)
                           :operations operations :emit #(do (print (display %)) (flush))) worker))
        (finally (run! future-cancel (vals @jobs)))))))

(defn- run [{:keys [action eval prompt] :as opts}]
  (when (> (count (filter some? [action eval prompt])) 1)
    (throw (ex-info "Use just one of PROMPT, --eval, --repl or --models." {})))
  (let [env #(System/getenv %)
        settings (config/settings (config/read-config (:config opts)) opts env)
        direct? (or eval (= action :repl))
        connection (when-not direct? (provider/connect (config/connection-options settings env)))]
    (cond
      (= action :models) (list-models connection)
      (and (not direct?) (str/blank? (:model settings)))
      (throw (ex-info "Choose --model ID or PARENSAIL_MODEL. Use --models to list IDs." {}))
      :else
      (run-session (assoc (merge settings opts)
                          :workspace (sandbox/workspace (System/getProperty "parensail.workspace" "."))
                          :connection connection)))))

(defn -main [& args]
  (try
    (let [opts (parse args)]
      (if (= :help (:action opts)) (println usage) (run opts)))
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (display (or (ex-message e) (.getSimpleName (class e))))))
      (System/exit 1))
    (finally (shutdown-agents))))
