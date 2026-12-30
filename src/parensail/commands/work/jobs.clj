(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(defn- agents []
  (for [[id {:keys [model task write? state requests doing question]}] @(:jobs @client/current)]
    (cond-> {:id id :agent model :task task :writes (boolean write?) :state state :step (or requests 0)}
      doing (assoc :doing doing) question (assoc :question question))))

(defn- line
  "One row as the console has it, so :state is the name of a keyword."
  [{:keys [id label state exit agent task writes step doing question]}]
  (if agent
    (str id "  " (case state
                   "running" (str "step " step (when doing (str " · " doing)))
                   "asking" (str "asks: " question)
                   state)
         "  " (if writes "writes" "reads") "  " agent "\n    " (first (str/split-lines task)))
    (str id "  " state (when exit (str " (exit " exit ")")) "  " label)))

(def command
  {:repl? true :args "[id [offset]]" :help "Show agents and commands, or the output of one job. (stop-job \"id\") stops it"
   :run (fn ;; The rows of agents tell more than their entries in the table of jobs.
          ([_] (into (vec (agents)) (remove #(= :agent (:kind %))) (client/call! :jobs)))
          ([_ id] (client/call! :job-result id nil))
          ([_ id offset] (client/call! :job-result id offset)))
   :show (fn [{:keys [ui]} found]
           (term/message! ui (if (map? found)
                               (let [{:keys [id out progress next]} found]
                                 (str (line found) "\n" (or out progress) (when next (str "\nMore: (jobs " (pr-str id) " " next ")"))))
                               (if (seq found) (str/join "\n" (map line found)) "No jobs."))))})
