;; An example for :hooks-file. It keeps helper agents from using up a budget: it reads
;; a forecast now and then, and refuses new helpers while the budget would run out
;; before it is renewed. The last value of the file is the map of hooks.
;;
;; Each function gets a map with :session, :workspace, :saved?, :agent? (true for a helper
;; agent) and four functions: (note! text) tells the model with its next result or prompt,
;; (tell! text) also starts a turn, (notice! text) shows you a line, and
;; (mcp "server" "tool" {...}) calls a tool of a server in the settings.
;;
;; :before-call also gets :function and :args. A cell is "repl" with its code, and a new
;;   helper is "agent/spawn". It returns why the call must not run and what to do instead,
;;   or nil. If it fails or takes 10 seconds, the call does not run.
;; :on-cell runs before an approved cell of a model that can write, not for a line
;;   you type. It also gets :cell (an ID), :model and :effort. For a helper it gets
;;   :agent-id and :agent-session (the helper's saved chat ID, or nil), and :workspace
;;   is its worktree. :session is always your chat. Return nil or a function of one
;;   argument. It gets :succeeded, :failed or :stopped when the cell ends, even in the
;;   background. Cells can overlap, but a hook gets only one call at a time in a chat.
;;   Each has 10 seconds. Errors do not stop work. Esc does not wait for the end hook.
;;   If the start takes longer, the function that it returns still gets the end of the cell.
;; :on-message also gets :role and :content. Nothing waits for it.
;; :on-waiting also gets :reason, which is "question", "done" or "failed", and :text. It is
;;   not called while work runs in the background.
;; :beside can loop and sleep. It is interrupted at the end of the chat, and starts again
;;   after (reload) and in another directory.
;; :functions maps "space/name" to its :usage and to :invoke, which gets the map and then
;;   the arguments.
;; :memory is in shared-memory.clj.
;;
;; To use several maps of hooks, end the file with (parensail.hooks/compose map-1 map-2).
;; All functions for an event stay active. Together they have its time limit, but each
;; :on-cell has its own. Two maps cannot have the same name in :functions or :memory.
;; merge would drop functions.
(require '[clojure.data.json :as json]
         '[clojure.java.shell :as shell]
         '[clojure.string :as str])

(def forecast-command
  "Prints JSON such as {\"left\": 120, \"per_hour\": 10, \"hours_to_renewal\": 24}."
  ["budget-forecast" "--json"])

(def forecast "The last forecast, or why there is none as :problem." (atom {:problem "not read yet"}))

(defn refresh! []
  (reset! forecast
          (try (let [{:keys [exit out err]} (apply shell/sh forecast-command)]
                 (if (zero? exit)
                   (json/read-str out :key-fn keyword)
                   {:problem (str/trim err)}))
               (catch java.io.IOException e {:problem (ex-message e)}))))

(defn runs-dry? [{:keys [left per_hour hours_to_renewal]}]
  (boolean (and left per_hour (< left (* per_hour hours_to_renewal)))))

(defn describe [{:keys [left per_hour hours_to_renewal problem] :as now}]
  (if problem
    (str "The budget forecast is missing (" problem "). Helpers are allowed.")
    (str "Budget: " left " left, " per_hour " used per hour, renewed in " hours_to_renewal " hours. "
         (if (runs-dry? now) "New helpers are on hold." "Helpers are allowed."))))

{:beside (fn [_] (while true (refresh!) (Thread/sleep 1800000)))
 :before-call (fn [{:keys [function]}]
                (when (and (= "agent/spawn" function) (runs-dry? @forecast))
                  (str (describe @forecast) " Finish the work yourself, without a helper.")))
 :functions {"budget/show" {:usage "(budget/show) reads the forecast and tells whether new helpers are allowed"
                            :invoke (fn [_] (describe (refresh!)))}}}
