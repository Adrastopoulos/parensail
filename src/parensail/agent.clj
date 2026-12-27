(ns parensail.agent
  "The agent loop. It runs in the live image, so a running session can replace
  any function here. Each round calls `step` again, and so uses its new
  definition. The caller supplies every effect: :complete, :evaluate,
  :checkpoint!, :on-request and :steer!. A prompt, a correction and the value of a
  cell are text or, with images, a map of :content and :images."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.attachment :as attachment]
            [parensail.context :as context]))

(def instructions (slurp (io/resource "parensail/system.md")))

(defn initial-history [{:keys [workspace model operations read-only? helpers read-paths restarted?
                               guidance unattended? interrupted? executables session-id history? live-note mode scratch-origin]}]
  [{:role "system"
    :content (str instructions
                  "\nModel: " (pr-str model)
                  "\nWorking directory: " (pr-str (str workspace))
                  (when scratch-origin
                    (str ", private scratch space where the user does not look. They started in " (pr-str (str scratch-origin))))
                  "\nSandbox: " (if read-only? "read-only" "writable only here. Git commits work; its config and hooks are protected")
                  ". Code and sh have no network"
                  (when-let [web (seq (keep (fn [[name use]] (when (contains? operations name) use))
                                            [["web/read" "(web/read url) returns response headers and raw HTML"]
                                             ["web/page" "(web/page url) readable text"]
                                             ["web/search" "(web/search \"words\") finds sources"]]))]
                    (str ", but " (str/join ", " web)))
                  (when (contains? operations "host/run")
                    (str "\nOutside the sandbox: (host/run \"shell line\") has the network and all files of the user. "
                         (cond (= mode :full) "It runs without a question."
                               unattended? "Nobody can answer now, so only granted commands run."
                               :else "The user confirms each line, so put the whole job in one, with the check of its result.")
                         " When a task needs this, start with it. A try in the sandbox first cannot work."))
                  (when session-id (str "\nSession: " session-id (when-not history? " (not saved)")))
                  (when (seq executables) (str "\nExtra executables: " (pr-str (mapv #(.getName (io/file %)) executables))))
                  (when (seq read-paths) (str "\nRead-only mounts: " (pr-str read-paths)))
                  (when restarted? "\nFresh REPL. Earlier bindings are gone; file changes remain.")
                  (when interrupted? "\nThe previous task was interrupted. Its actions may have partially completed.")
                  (when live-note (str "\n" live-note))
                  (when (contains? operations "memory/save")
                    "\nWith memory/save, keep facts for later sessions: the user's standing preferences, decisions, and what took effort to find. Name their sources.")
                  (when-let [servers (get-in operations ["mcp/servers" :usage])]
                    (str "\n" servers ". (mcp/tools server) lists tools, (mcp/tools server tool) gives the schema. (mcp/call server tool args) takes a map."))
                  (when (and (not unattended?) (contains? operations "job/start"))
                    (str "\nFor long work use (job/start \"shell line\")"
                         (when (contains? operations "job/watch-pr") " or (job/watch-pr \"owner/repo\" number); use {:host true} on job/start for host commands")
                         ". Do other work, then end the turn. Completion wakes you. Do not poll."))
                  (when (contains? operations "policy/check")
                    "\nPersonal command policy applies even in full access. Respect refusals.")
                  (when (seq helpers) (str "\nUser definitions:\n" helpers))
                  guidance
                  (when-let [rules (get-in operations ["rule/load" :usage])] (str "\n" rules))
                  (when-let [skills (get-in operations ["skill/load" :usage])] (str "\n" skills)))}])

(defn tool
  "Assemble the actual callable names once per turn. Documentation stays
  available through the runtime instead of being repeated on every call."
  [functions]
  {:name "repl"
   :description (str "Evaluate Clojure in the session's persistent workspace JVM. Returns printed output and the last value."
                     (when (contains? functions "file/view")
                       "\n(file/view \"a\" \"b\") prints numbered files. (file/view \".\") previews a small folder in one call. (sh \"shell line\") returns :exit :out :err.")
                     (when (contains? functions "file/edit")
                       "\n(file/edit path old new) replaces one exact match, (file/write path text) writes a file. Both show the user a diff.")
                     (when (seq functions) (str "\nBindings: " (str/join " " (keys functions))))
                     (when (contains? functions "self/doc") "\nFunction help: (self/doc name)."))
   :parameters {:type "object" :required ["title" "code"] :additionalProperties false
                :properties {:title {:type "string" :description "Visible action label, 2–5 words. E.g. Run pricing tests. No reasoning."}
                             :code {:type "string"}}}})

(defn tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        {:strs [code title]} (when (= name "repl")
                               (try (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw)
                                    (catch Exception _ nil)))
        result {:role "tool" :tool_call_id id}]
    (if (or (not (string? code)) (str/blank? code))
      (assoc result :content "Invalid tool call. Use repl with a non-empty code string.")
      (try
        (merge result (attachment/content (evaluate code (when (and (string? title) (not (str/blank? title))) title))))
        (catch clojure.lang.ExceptionInfo e
          (if (:redirected (ex-data e))
            (assoc result :skipped? true :content (ex-message e))
            (throw e)))))))

(defn- skip-calls [completed calls reason]
  (into completed (map (fn [{:keys [id]}] {:role "tool" :tool_call_id id :content reason :skipped? true})) calls))

(defn tools [{:keys [evaluate checkpoint! steer!]} messages calls]
  ;; A new instruction can supersede an in-flight plan. Acknowledge all tool IDs
  ;; without executing superseded actions or leaving half a round on disk.
  (loop [completed messages, [call & more :as pending] calls]
    ;; A stop between two calls must not erase the result just returned.
    ;; The unstarted suffix still needs one acknowledgement per tool ID.
    (when (Thread/interrupted)
      (when checkpoint! (checkpoint! (skip-calls completed pending "Not run. Work stopped.")))
      (throw (InterruptedException.)))
    (if-let [input (when steer! (steer!))]
      (conj (skip-calls completed pending "Not run. The user redirected this task.")
            (merge {:role "user"} (attachment/content input)))
      (if-not call
        completed
        (do
            ;; Publish the last success before starting another write. Only the
            ;; first pending call can be in flight if the process dies here.
          (when checkpoint!
            (checkpoint! (-> completed
                             (skip-calls [call] "Interrupted. Inspect the workspace before retrying; effects may be partial.")
                             (skip-calls more "Not run. Previous call interrupted."))))
          (when (Thread/interrupted) (throw (InterruptedException.)))
          (recur (conj completed (tool-result evaluate call)) more))))))

(defn step
  "One round: a model reply, then its tool calls. Returns the next state. It has
  :done? when the reply made no call and so ends the turn."
  [{:keys [complete on-request checkpoint! turn-limit functions operations] :as session}
   {:keys [messages projection requests tools-budget answers-budget] :as state}]
  (when (Thread/interrupted) (throw (InterruptedException.)))
  ;; Only bounded callers (e.g. a delegated reviewer) supply a request limit.
  (when (and turn-limit (>= requests turn-limit))
    (throw (ex-info "Agent reached its request budget." {:turn-limit turn-limit})))
  (when on-request (on-request (dissoc projection :messages)))
  (let [{:keys [tool_calls] :as reply} (complete (tool (or functions operations)) (:messages projection))
        answered (conj messages reply)]
    (if-not (seq tool_calls)
      (assoc state :messages answered :done? true)
      (let [round (tools session answered tool_calls)]
        (when checkpoint! (checkpoint! round))
        (assoc state :messages round :requests (inc requests)
               :projection (context/advance projection messages round tools-budget answers-budget))))))

(defn turn [session history prompt]
  (let [tools-budget (or (:tool-history-chars session) context/default-tool-budget)
        answers-budget (or (:answer-history-chars session) context/default-answer-budget)
        start (conj history (merge {:role "user"} (attachment/content prompt)))]
    (loop [state {:messages start :requests 0 :tools-budget tools-budget :answers-budget answers-budget
                  :projection (context/project start tools-budget answers-budget)}]
      (if (:done? state)
        (:messages state)
        (recur (step session state))))))

(defn run
  "One user turn after earlier messages. Returns the whole transcript, in which
  the first message is the system prompt."
  [session messages prompt]
  (turn session (into (initial-history session) messages) prompt))
