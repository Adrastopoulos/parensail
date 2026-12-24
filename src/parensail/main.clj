(ns parensail.main
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.config :as config]
            [parensail.console :as console]
            [parensail.duration :as duration]
            [parensail.history :as history]
            [parensail.improve :as improve]
            [parensail.provider :as provider]
            [parensail.sandbox :as sandbox]
            [parensail.session :as session]
            [parensail.sessions :as sessions]
            [parensail.terminal :as term]
            [parensail.workspace :as workspace])
  (:import [org.jline.terminal TerminalBuilder]))

(def ^:private usage
  "Usage: parensail [options] [PROMPT]
       parensail --resume [ID] | --sessions | --repl | --eval FORM | --acp

Interactive work runs in the workspace sandbox. Host operations require consent.
Piped text is one prompt and cannot answer a permission request.

  -C, --workspace DIR   Work in DIR instead of the launch directory
  --model ID            Select a model; --models lists available IDs
  --provider NAME       Select a configured endpoint
  --effort LEVEL        Set reasoning effort
  --resume [ID]         Resume any ID here; no ID selects the latest local chat
  --sessions            List saved chats across directories
  --no-history          Keep this conversation in memory only
  --persist TIME        Unattended sandbox work for at most TIME (e.g. 8h)
  --auto                No prompts. Run workspace cells; block ungranted host actions.
  --read PATH           Also mount a file or directory read-only (repeatable)
  --tool FILE           Add a trusted executable to the workspace PATH (repeatable)
  --read-only           Block writes and disable host operations
  --ask                 Confirm every model-generated cell
  --yes                 Run sandboxed cells in scripts without prompting
  --allow-command EDN   Preapprove one exact host/run argument vector (repeatable)
  --allow-search        Allow web searches for this invocation, not URL reads or other tools
  --dev                 Enable sandboxed live definitions and this folder's saved image
  --improve N           Try up to N reviewed live changes (1–20) for PROMPT. Saves
                        verified definitions privately for --dev. Default 15m total;
                        --persist TIME sets the deadline. No workspace writes.
  --inline              Keep interactive output in normal terminal scrollback
  --mouse               Capture wheel and drag in fullscreen instead of native selection
  --trace MODE          Interactive cell detail: quiet, compact (default), full
  --verbose             Full cells and results; scripts send them to stderr
  --repl                Open a sandboxed Clojure REPL without a model
  --eval FORM           Evaluate one cell and exit
  --acp                 Serve an Agent Client Protocol client over stdio
  --config FILE         Read trusted EDN settings (default ~/.config/parensail/config.edn)

Starting in your home directory or above opens a private scratch folder instead.
Files there persist. /cd DIR keeps the conversation and resets the worker and grants.
Explicit --resume ID and /resume ID keep the current directory; use -C to choose it.
Use /new for an empty conversation. /history ID reads a saved chat without switching.
/self source /resume inspects the running release. /live verifies and manages overrides.
In --dev, live/NAME definitions become /NAME commands. Run /live save to keep the
verified definitions privately in this folder's profile, /live undo to roll back or
/live reset to restore built-ins in memory. Omit --dev to bypass saved definitions.

Set PARENSAIL_BASE_URL (including API version path), PARENSAIL_MODEL and, if needed,
PARENSAIL_API_KEY and PARENSAIL_PROTOCOL (openai-chat, openai-responses or anthropic-messages).

Example config.edn:
{:provider :local :model \"model-id\"
 :providers {:local {:protocol :openai-chat :base-url \"http://localhost:8000/v1\"}}
 :web true :commands true :agents true}

A profile can set :api-key-env to the name of a credential variable.
Set :context-windows {\"model-id\" 128000} globally or per provider for models whose
catalog omits the window. The terminal shows reported input, not an estimate.
:web true enables direct reads by approval and Exa search over MCP (keyless quota).
Use /open URL to read a page without searching. To use your own Exa quota, set
:web {:api-key-env \"EXA_API_KEY\"}. Only the approved search provider receives that key.
Use :web {:search false} for reads only, or :web {:search {:server :name :tool \"search\"}}
for an existing MCP tool accepting {:query text}. /search sends your query directly;
/web on allows agent searches until reset. Never include confidential terms in queries.
Use :mcp {:name {:command \"...\" :args [...]}} for stdio or
:mcp {:name {:url \"https://example.org/mcp\" :token-env \"TOKEN\"}} for HTTP.
:init-file names a sandboxed prelude next to config.edn. The first model request,
/tools or evaluation loads it. Opening or resuming a session does not run it.
:executables lists additional absolute or ~/ tool paths. Only the named files are
readable, not siblings or private libraries. System commands take precedence.
Global AGENTS.md and skills/NAME/SKILL.md live in :guidance-dir (defaults to the
Parensail configuration directory). By default ~/.agents/skills is also searched;
setting :guidance-dir explicitly replaces both user locations. Workspace guidance
lives in AGENTS.md and .agents/skills/NAME/SKILL.md. Subdirectory guidance and
skill bodies load on demand. Only descriptions enter the initial skill catalog.
:tool-history-chars overrides the tool history limit. Default: one character per
known context token, up to 131072 characters, or 65536 when the window is unknown.
This limits retained text, not tokens. The latest exchange always stays intact.
:answer-history-chars (16384) limits earlier answers, in addition to the latest.
Use /context to see omissions and /recall to search the full conversation.
:command-timeout-seconds optionally bounds project/run and host/run commands.
Saved sessions include prompts and tool results in local plaintext. Use --no-history
for sensitive work. Resuming restores the conversation, not live variables or grants.")

(defn- parse [args]
  (loop [[arg value & more :as args] args, opts {}]
    (case arg
      nil opts
      ("--help" "-h") {:action :help}
      ("--models" "--repl" "--sessions" "--acp")
      (do (when (:action opts) (throw (ex-info "Select one mode." {})))
          (recur (next args) (assoc opts :action (keyword (subs arg 2)))))
      "--read-only" (recur (next args) (assoc opts :read-only? true))
      ("--yes" "--ask" "--auto" "--verbose" "--no-history" "--allow-search" "--inline" "--mouse" "--dev")
      (recur (next args) (assoc opts (keyword (subs arg 2)) true))
      "--resume" (if (or (nil? value) (= value "-C") (str/starts-with? value "--"))
                   (recur (next args) (assoc opts :resume :latest))
                   (recur more (assoc opts :resume value)))
      ("-C" "--workspace" "--config" "--provider" "--model" "--effort" "--eval" "--persist" "--improve" "--read" "--tool" "--allow-command" "--trace")
      (do (when (or (str/blank? value) (= value "-C") (str/starts-with? value "--"))
            (throw (ex-info (str "Expected a value after " arg) {})))
          (recur more (case arg
                        ("--workspace" "-C") (assoc opts :directory value)
                        "--persist" (assoc opts :budget (duration/parse value))
                        "--improve" (assoc opts :improve (improve/cycles value) :dev true)
                        "--allow-command" (update opts :allowed-commands (fnil conj []) (edn/read-string value))
                        "--read" (update opts :read-paths (fnil conj []) value)
                        "--tool" (update opts :executables (fnil conj []) value)
                        (assoc opts (keyword (subs arg 2)) value))))
      (if (str/starts-with? arg "-")
        (throw (ex-info (str "Unknown option: " arg) {}))
        (assoc opts :prompt (str/join " " args))))))

(defn- approve-once [tty? action]
  (when tty?
    (binding [*out* *err*]
      (println (term/display (pr-str action)))
      (print "Allow once? [y/N] ") (flush))
    (= "y" (read-line))))

(defn- script [{:keys [eval prompt budget verbose tty? improve] :as settings} render!]
  (let [events (fn [{:keys [type text code title]}]
                 (when (and render! (not= :delta type)) (render! nil))
                 (case type
                   :delta (if render! (render! text) (do (print (term/display text)) (flush)))
                   :notice (term/message! nil text)
                   :cell (cond verbose (term/message! nil code)
                               (and render! title (not= "quiet" (:trace settings)))
                               (term/message! nil (str "  " title)))
                   :result (when verbose (term/message! nil text))
                   nil))
        session (session/open-session
                 (assoc settings :event! events :interactive? tty?
                        :approve (partial approve-once (and tty? (not budget)))
                        :yes (or (:yes settings) improve (and budget (not (:ask settings))))))]
    (try
      (cond
        eval (println (term/display (session/evaluate! session eval true)))
        improve (session/improve! session improve prompt (or budget (duration/parse "15m")) true)
        prompt (do (session/prompt! session prompt budget) (when-not render! (println)))
        :else (doseq [line (take-while #(and % (not= "/exit" (first (commands/parse %)))) (repeatedly read-line))
                      :when (not (str/blank? line))]
                (println (term/display (session/evaluate! session line)))))
      (finally
        ((:close! session))
        (when render! (render! nil))))))

(defn- run [{:keys [action eval prompt resume no-history ask yes auto budget] :as opts}]
  (when (or (> (count (filter some? [action eval prompt])) 1)
            (and resume (or action eval no-history)) (and ask (or yes auto budget))
            (and (:allow-search opts) (:read-only? opts))
            (and (:improve opts) (or action eval ask no-history (str/blank? prompt)))
            (and (:dev opts) (:read-only? opts))
            (and (:inline opts) (:mouse opts))
            (and no-history (= action :sessions)))
    (throw (ex-info "Incompatible options. See parensail --help." {})))
  (let [env #(System/getenv %)
        cwd (System/getProperty "parensail.workspace" ".")
        location (when-not (#{:help :models :acp} action) (workspace/start cwd (:directory opts)))
        config (config/settings (config/read-config (:config opts)) opts env)
        direct? (or eval (= action :repl))
        tty? (boolean (some-> (System/console) .isTerminal))
        interactive? (and tty? (not prompt) (not eval))
        settings (assoc (merge config opts location) :tty? tty? :global-resume? (not= action :acp)
                        :dev (boolean (:dev opts))
                        :reserved (when (:dev opts) (into #{"/quit"} (map :name) builtins/all))
                        :save? (and (not direct?) (not no-history) (or resume interactive? budget (:improve opts)))
                        :configured-executables (:executables config)
                        :executables (into (or (:executables config) []) (:executables opts))
                        :allowed-commands (:allowed-commands opts))
        settings (if (:switched? opts) (workspace/drop-grants settings) settings)]
    (when (and (:allow-search opts) (or (not (:web settings)) (not (get (:web settings) :search true))))
      (throw (ex-info "Enable search with :web true or a named search provider first." {})))
    (when-not (contains? #{nil "quiet" "compact" "full"} (:trace settings))
      (throw (ex-info "Choose quiet, compact or full for --trace." {})))
    (if (= action :sessions)
      (println (term/display (sessions/listing (history/all-recent settings))))
      (let [connection (when-not direct? (provider/connect (config/connection-options config env)))
            settings (assoc settings :connection connection)]
        (cond
          (= action :models) (doseq [model (provider/models connection)] (println (term/display model)))
          (= action :acp) ((requiring-resolve 'parensail.acp/serve!)
                           #(session/open-session (merge settings {:interactive? true :save? (not no-history)} %))
                           :no-history no-history :fork? true
                           :list-sessions (fn [dir]
                                            (let [folder (if dir (sandbox/workspace dir)
                                                             (:workspace (workspace/start cwd (:directory opts))))]
                                              (map #(assoc % :cwd folder)
                                                   (history/recent (assoc settings :workspace folder))))))
          interactive? (console/run settings (commands/registry builtins/all direct?))
          (and tty? prompt) (with-open [tty (-> (TerminalBuilder/builder) (.system true) (.nativeSignals false) .build)]
                              (script settings (term/stdout-stream tty)))
          (or prompt direct?) (script settings nil)
          :else (let [text (slurp *in*)]
                  (when-not (str/blank? text) (script (assoc settings :prompt text) nil))))))))

(defn -main [& args]
  (try
    (let [opts (parse args)
          restart (System/getProperty "parensail.resume")]
      (cond
        (= :help (:action opts)) (println usage)
        (= :reload (run (if (seq restart)
                          (merge (dissoc opts :model :effort) (select-keys (edn/read-string restart) [:resume :directory :switched?]))
                          opts)))
        (System/exit 75)))
    (catch InterruptedException _
      (binding [*out* *err*] (println "Stopped."))
      (System/exit 130))
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (term/display (or (ex-message e) (.getSimpleName (class e))))))
      (System/exit 1))
    (finally (shutdown-agents))))
