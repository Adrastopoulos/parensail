(ns parensail.agent
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.activity :as activity]
            [parensail.context :as context]
            [parensail.provider :as provider]))

(def ^:private instructions (slurp (io/resource "parensail/system.md")))

(defn initial-history [{:keys [workspace model operations read-only? helpers read-paths restarted?
                               guidance unattended? interrupted? executables session-id history?]}]
  [{:role "system"
    :content (str instructions
                  "\nModel: " (pr-str model)
                  "\nWorking directory: " (pr-str (str workspace))
                  "\nSandbox: offline, " (if read-only? "read-only" "writable here except .git")
                  (when unattended? "; unattended, ungranted host actions blocked")
                  (when session-id (str "\nSession: " session-id (when-not history? " (not saved)")))
                  (when (seq executables) (str "\nExtra executables: " (pr-str (mapv #(.getName (io/file %)) executables))))
                  (when (seq read-paths) (str "\nRead-only mounts: " (pr-str read-paths)))
                  (when restarted? "\nFresh REPL. Earlier bindings are gone; file changes remain.")
                  (when interrupted? "\nThe previous task was interrupted. Its actions may have partially completed.")
                  (when (seq helpers) (str "\nUser definitions:\n" helpers))
                  guidance
                  (when-let [skills (get-in operations ["skill/load" :usage])] (str "\n" skills)))}])

(defn- tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        {:strs [code title]} (when (= name "repl")
                               (try (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw)
                                    (catch Exception _ nil)))
        result {:role "tool" :tool_call_id id}]
    (if (or (not (string? code)) (str/blank? code))
      (assoc result :content "Invalid tool call. Use repl with a non-empty code string.")
      (try
        (assoc result :content (evaluate code (when (and (string? title) (not (str/blank? title))) title)))
        (catch clojure.lang.ExceptionInfo e
          (if (:redirected (ex-data e))
            (assoc result :skipped? true :content (ex-message e))
            (throw e)))))))

(defn- skip-calls [completed calls reason]
  (into completed (map (fn [{:keys [id]}] {:role "tool" :tool_call_id id :content reason :skipped? true})) calls))

(defn- tools [{:keys [evaluate checkpoint! steer!]} messages calls]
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
            {:role "user" :content input})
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

(defn turn [{:keys [on-request checkpoint! turn-limit functions operations] :as session} history prompt]
  (let [session (assoc session :tool (provider/tool (or functions operations)))
        tools-budget (or (:tool-history-chars session) context/default-tool-budget)
        answers-budget (or (:answer-history-chars session) context/default-answer-budget)
        start (conj history {:role "user" :content prompt})]
    (loop [messages start, projection (context/project start tools-budget answers-budget), requests 0]
      (when (Thread/interrupted) (throw (InterruptedException.)))
      ;; Only bounded callers (e.g. a delegated reviewer) supply a request limit.
      (when (and turn-limit (>= requests turn-limit))
        (throw (ex-info "Agent reached its request budget." {:turn-limit turn-limit})))
      (when on-request (on-request (dissoc projection :messages)))
      (let [{:keys [tool_calls] :as reply} (activity/during (:meter session) :provider
                                                            #(provider/complete session (:messages projection)))
            answered (conj messages reply)]
        (if (seq tool_calls)
          (let [round (tools session answered tool_calls)]
            (when checkpoint! (checkpoint! round))
            (recur round (context/advance projection messages round tools-budget answers-budget) (inc requests)))
          answered)))))
