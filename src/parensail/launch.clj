(ns parensail.launch
  "Turns the options of a command line and the settings into a chat, an answer or a server."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.config :as config]
            [parensail.image :as image]
            [parensail.platform :as platform]
            [parensail.provider :as provider]
            [parensail.provider.access :as access]
            [parensail.script :as script]
            [parensail.security.sandbox :as sandbox]
            [parensail.server :as server]
            [parensail.session.core :as session]
            [parensail.session.history :as history]
            [parensail.session.sessions :as sessions]
            [parensail.setup :as setup]
            [parensail.ui.terminal :as term]
            [parensail.workspace.directory :as workspace]
            [parensail.workspace.suggestions :as suggestions])
  (:import [org.jline.terminal TerminalBuilder]))

(defn terminal? []
  (boolean (some-> (System/console) .isTerminal)))

(defn on-terminal!
  "Calls f with a function that writes Markdown to this terminal, a piece at a time and nil
  at the end."
  [f]
  (with-open [tty (-> (TerminalBuilder/builder) (.system true) (.nativeSignals false) .build)]
    (f (term/stdout-stream tty))))

(defn saved-chats
  "The list of all saved chats."
  [opts]
  (sessions/listing (history/all-recent (merge (config/read-config (:config opts)) opts))))

(defn- work [{:keys [command prompt chat resume no-history budget image-files first?] :as opts}]
  (when-not (#{"eval" "models"} command) (image/prepare!))
  (let [env #(System/getenv %)
        cwd (System/getProperty "parensail.workspace" ".")
        location (when-not (#{"models" "acp"} command) (workspace/start cwd (:directory opts)))
        config (config/settings (config/read-config (:config opts)) opts env)
        direct? (contains? #{"eval" "repl"} command)
        chat? (contains? #{"" "resume"} command)
        tty? (terminal?)
        interactive? (and tty? (or chat (not prompt)) (not= "eval" command))
        settings (assoc (merge {:memory true :mouse true :commands true :agents true} config opts location) :tty? tty? :direct? direct? :global-resume? (not= "acp" command)
                        :file-mentions? (and chat? (boolean (or prompt tty?)))
                        :save? (and (not direct?) (not no-history) (or resume interactive? budget))
                        :configured-executables (:executables config)
                        :executables (into (or (:executables config) []) (:executables opts))
                        :allowed-commands (:allowed-commands opts))
        ;; A :prompt in the settings means one answer and no chat.
        settings (if chat (-> settings (dissoc :prompt) (assoc :message prompt)) settings)
        settings (if (:switched? opts) (workspace/drop-grants settings) settings)]
    (when (and (:allow-search opts) (not (map? (:search (:web settings)))))
      (throw (ex-info "Name a search server in the settings first. `parensail help settings` shows how." {})))
    (when (and image-files interactive?)
      (throw (ex-info "Use --image with a prompt. In the terminal, paste or drag the image." {})))
    (let [connection (when-not direct? (access/connect (merge config location) env))
          settings (assoc settings :connection connection)]
      (cond
        (= "models" command) (doseq [model (provider/models connection)] (println (term/display model)))
        (= "acp" command) ((requiring-resolve 'parensail.protocol.acp/serve!)
                           (fn [options]
                             (let [live (image/open settings)
                                   options (merge settings {:interactive? true :save? (not no-history) :image live} options)
                                   session (try (session/open-session options)
                                                (catch Throwable e (image/close! live) (throw e)))]
                               (assoc session
                                      :prompt! (fn [& args]
                                                 (image/person-present! live)
                                                 (apply (:prompt! session) args))
                                      :close! #(try ((:close! session)) (finally (image/close! live))))))
                           :no-history no-history :fork? true
                           :list-sessions (fn [dir]
                                            (let [folder (if dir (sandbox/workspace dir)
                                                             (:workspace (workspace/start cwd (:directory opts))))]
                                              (map #(assoc % :cwd folder)
                                                   (history/recent (assoc settings :workspace folder))))))
        interactive? (let [outcome (server/run (cond-> settings
                                                 first? (assoc :welcome {:note setup/rights :starters (suggestions/for-folder (:workspace settings))})))]
                       (if (= :reload outcome) outcome (when outcome (println outcome))))
        (and tty? prompt) (on-terminal! #(script/run! settings %))
        (or prompt direct?) (script/run! settings nil)
        :else (let [text (slurp *in*)]
                (when-not (str/blank? text) (script/run! (assoc settings :prompt text) nil)))))))

(defn- choose-service!
  "Asks for a model service in this terminal. Returns what to tell the person."
  [opts]
  (platform/check!)
  (:text (setup/start! {:env #(System/getenv %) :file (config/settings-file (:config opts))
                        :settings (workspace/start (System/getProperty "parensail.workspace" ".") (:directory opts))
                        :forms? (terminal?)})))

(defn run!
  "Runs what the options say. Returns :reload if the program must start again."
  [{:keys [command prompt chat image-files] :as opts}]
  (when (and chat (not prompt)) (throw (ex-info "--chat needs a prompt, the first message of the chat." {})))
  (when (and chat (not (terminal?)))
    (throw (ex-info "--chat needs a terminal. Without one, leave it out to get one answer." {})))
  (when (and image-files (not prompt)) (throw (ex-info "--image needs a prompt. In a chat, paste or drag the image." {})))
  (let [first? (and (terminal?) (contains? #{"" "resume" "models"} command) (setup/needed? (:config opts) #(System/getenv %)))]
    (if (= "setup" command)
      (some->> (choose-service! opts) println)
      (do (when first? (println (choose-service! opts)))
          (work (cond-> opts (and first? (not= "models" command) (or chat (not prompt))) (assoc :first? true)))))))
