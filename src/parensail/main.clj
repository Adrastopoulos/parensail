(ns parensail.main
  "Starts the application: reads the command line, chooses what to run, and ends with an
  exit code."
  (:refer-clojure :exclude [run!])
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [parensail.launch :as launch]
            [parensail.manual :as manual]
            [parensail.options :as options]
            [parensail.platform :as platform]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.release :as release]
            [parensail.runtime :as runtime]
            [parensail.ui.glass :as glass]
            [parensail.ui.overview :as overview]
            [parensail.ui.terminal :as term]
            [parensail.workspace.directory :as workspace]))

(defn- show-page! [topic]
  (let [text (cond (nil? topic) (str "Pages of the manual. `parensail help TOPIC` shows one.\n\n" (manual/index) "\n  options       All options of the command line.")
                   (= "options" topic) (options/page)
                   :else (or (manual/page topic)
                             (throw (ex-info (str "The manual has no page " (pr-str topic) ". `parensail help` lists them.") {}))))]
    (if (and topic (launch/terminal?))
      (launch/on-terminal! (fn [write!] (write! text) (write! nil)))
      (println text))))

(defn- chosen-folder
  "The canonical directory that -C names, or nil without it."
  [{:keys [directory]}]
  (when directory (:workspace (workspace/start (System/getProperty "parensail.workspace" ".") directory))))

(defn- show-chats! [folder]
  (if (and (launch/terminal?) (glass/able?))
    (let [scope {:only-workspace folder}]
      (overview/show! {:folder folder
                       :conditions #(peers/conditions {} folder)
                       :question (fn [id]
                                   (let [asked (peers/question scope id)]
                                     (when (or (nil? folder) (= :older asked) (= folder (:folder asked))) asked)))
                       :answer! #(peers/answer! scope %1 %2 %3)}))
    (println (term/display (overview/text {:chats (peers/conditions {} folder) :folder folder})))))

(defn- brief
  "What a chat does, without anything that a person or a model wrote. A chat answers from
  another process, so a value of another shape is left out: it could be such text."
  [{:keys [id state quietSeconds jobs]}]
  (let [amount #(when (nat-int? %) %)]
    {:id (when (and (string? id) (= id (some-> id parse-uuid str))) id)
     :state (or (#{"idle" "works" "asks" "silent"} state) "unknown")
     :quietSeconds (amount quietSeconds)
     :jobs (amount jobs)
     :waiting (= "asks" state)}))

(defn- show-status! [{brief? :brief :as opts}]
  (doseq [chat (peers/conditions {} (chosen-folder opts))]
    (println (json/write-str (if brief? (brief chat) chat) :escape-slash false))))

(defn- show-version! []
  (let [{:keys [version revision]} (runtime/info)]
    (println (str "Parensail " (or version "from a checkout") (when revision (str " (" (subs revision 0 7) ")"))))))

(defn- run!
  "Runs one command line. Returns :reload if the program must start again."
  [{:keys [command help version topic saved] :as opts}]
  (cond
    help (println (if (= "" command) (options/help) (options/help command)))
    version (show-version!)
    (= "help" command) (show-page! topic)
    (= "bridge" command) ((requiring-resolve 'parensail.protocol.workspace/serve!) opts)
    (= "status" command) (show-status! opts)
    (and (= "chats" command) saved) (println (term/display (launch/saved-chats opts (chosen-folder opts))))
    (= "chats" command) (show-chats! (chosen-folder opts))
    :else (launch/run! opts)))

(defn- after-restart
  "The launcher starts the program again with the same command line. The chat goes on, and
  its first message was sent before. After an update, the command line can have spellings of
  the earlier release, which must not end the chat."
  [args restart]
  (merge (dissoc (try (options/parse args) (catch clojure.lang.ExceptionInfo _ (options/known args))) :model :effort :prompt :chat)
         {:command "resume"}
         (select-keys (edn/read-string restart) [:resume :directory :switched? :provider :provider-changed?])))

(defn- check-output!
  "Throws if something that was printed could not be written. System/out only
  remembers a failed write and never throws."
  []
  (flush)
  (when (.checkError System/out)
    (throw (ex-info "The output could not be written. The disk can be full, or the program that reads the output has ended. Correct this. Before you run the command again, check what it has already done." {}))))

(defn start
  "Runs the application with these arguments and returns the exit code."
  [& args]
  (try
    (let [restart (System/getProperty "parensail.resume")
          opts (if (seq restart) (after-restart args restart) (options/parse args))]
      (release/remember!)
      (let [outcome (run! opts)]
        ;; The chat owns its terminal, and an ACP client may end before its last message.
        (when-not (or (launch/terminal?) (and (= "acp" (:command opts)) (not (:help opts))))
          (check-output!))
        (if (= :reload outcome) 75 0)))
    (catch InterruptedException _
      (binding [*out* *err*] (println "Stopped."))
      130)
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (term/display (or (ex-message e) (.getSimpleName (class e))))))
      1)))

(defn -main [& args]
  (platform/leave-terminal!)
  (let [code (apply start args)]
    (flush)
    ;; Work that did not react to its stop must not keep the process.
    (System/exit code)))
