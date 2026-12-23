(ns parensail.agent
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.provider :as provider]))

(def ^:private instructions (slurp (io/resource "parensail/system.md")))

(defn initial-history [{:keys [workspace model operations read-only? helpers read-paths restarted?
                               guidance unattended?]}]
  [{:role "system"
    :content (str instructions
                  "\nYou are Parensail. The configured model ID for this turn is " (pr-str model)
                  ". Use that exact ID when asked; it may be an endpoint alias."
                  "\nWorkspace: " (pr-str (str workspace)) ". "
                  (if read-only? "Read-only review; do not edit files."
                      "You can write within this workspace except .git.")
                  " The worker is sandboxed and offline. Its HOME is not the user's home."
                  (when (seq read-paths)
                    (str "\nAdditional read-only paths (use slurp or sh directly): " (pr-str read-paths)))
                  (when restarted?
                    "\nThis REPL was restarted. Prior definitions and jobs are gone. Inspect files for completed or partial changes; never replay a tool call just to recover state.")
                  (when unattended?
                    "\nUnattended: unapproved host actions are blocked. Stay in the sandbox; finish all feasible work and report any blocked actions.")
                  guidance
                  (when (seq operations)
                    (str "\nAvailable REPL functions (host actions may need approval):\n"
                         (str/join "\n" (map :usage (vals operations)))))
                  (when (seq helpers) (str "\nUser-defined REPL functions:\n" helpers)))}])

(defn- tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        {:strs [code title]} (when (= name "repl")
                               (try (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw)
                                    (catch Exception _ nil)))]
    {:role "tool" :tool_call_id id
     :content (if (and (string? code) (not (str/blank? code)))
                (evaluate code (when (and (string? title) (not (str/blank? title))) title))
                "Invalid tool call. Use repl with a non-empty code string.")}))

(defn- skip-calls [completed calls reason]
  (into completed (map (fn [{:keys [id]}] {:role "tool" :tool_call_id id :content reason :skipped? true})) calls))

(defn- tools [{:keys [evaluate checkpoint! steer!]} messages calls]
  ;; A new instruction can supersede an in-flight plan. Acknowledge all tool IDs
  ;; without executing superseded actions or leaving half a round on disk.
  (loop [completed messages, [call & more :as pending] calls]
    (when (Thread/interrupted) (throw (InterruptedException.)))
    (if-let [input (when steer! (steer!))]
      (conj (skip-calls completed pending "Not run. The user redirected this task.")
            {:role "user" :content input})
      (if-not call
        completed
        (do
          ;; A hard process exit during a cell must not restore an unqualified
          ;; pending prompt that could lead to replaying the write.
          (when checkpoint!
            (checkpoint! (skip-calls completed pending
                                     "Interrupted. Inspect the workspace before retrying; effects may be partial.")))
          (recur (conj completed (tool-result evaluate call)) more))))))

(defn- tool-message? [{:keys [role tool_calls]}]
  (or (= role "tool") (seq tool_calls)))

(defn- recent-context
  "Keep the full conversation on disk. Bound the repeated cost of old evaluations
  on the wire, not the size or number of user requests. Never split a tool round."
  [messages budget]
  (loop [i (dec (count messages)), remaining budget, keep-from nil]
    (if (neg? i)
      messages
      (let [{:keys [content tool_calls] :as message} (nth messages i)]
        (if-not (tool-message? message)
          (recur (dec i) remaining keep-from)
          (let [left (- remaining (count content)
                        (reduce + 0 (map #(count (get-in % [:function :arguments])) tool_calls)))]
            (if (and (neg? left) keep-from (seq tool_calls))
              ;; Native reasoning is bound to the original preceding messages.
              (let [prefix (remove tool-message? (subvec messages 0 keep-from))]
                (into [(update (first prefix) :content str
                               "\nOlder tool exchanges omitted. Check current files before acting.")]
                      (map #(with-meta % nil)) (concat (rest prefix) (subvec messages keep-from))))
              (recur (dec i) left (if (seq tool_calls) i keep-from)))))))))

(defn turn [{:keys [on-request checkpoint! turn-limit] :as session} history prompt]
  (loop [messages (conj history {:role "user" :content prompt}), requests 0]
    (when (Thread/interrupted) (throw (InterruptedException.)))
    ;; Only bounded callers (e.g. a delegated reviewer) supply a request limit.
    (when (and turn-limit (>= requests turn-limit))
      (throw (ex-info "Reviewer reached its request budget." {:turn-limit turn-limit})))
    (when on-request (on-request))
    (let [context (recent-context messages (or (:tool-history-chars session) 131072))
          {:keys [tool_calls] :as reply} (provider/complete session context)
          messages (conj messages reply)]
      (if (seq tool_calls)
        (let [round (tools session messages tool_calls)]
          (when checkpoint! (checkpoint! round))
          (recur round (inc requests)))
        messages))))
