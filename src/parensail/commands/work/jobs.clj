(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(defn- agents []
  (for [[id {:keys [model task write? done? requests doing]}] @(:jobs @client/current)]
    (cond-> {:id (subs id 0 8) :agent model :task task :writes (boolean write?) :done (boolean done?) :step (or requests 0)}
      doing (assoc :doing doing))))

(defn- line [{:keys [id label state outcome exit agent task writes done step doing]}]
  (if agent
    (str id "  " (if done "done" (str "step " step (when doing (str " · " doing))))
         "  " (if writes "writes" "reads") "  " agent "\n    " (first (str/split-lines task)))
    (str id "  " (name (or outcome state)) (when exit (str " (exit " exit ")")) "  " label)))

(def command
  {:repl? true :args "[id [offset]]" :help "Show agents, commands and watches, or the output of one job. (stop-job \"id\") stops it"
   :run (fn ([_] (into (vec (agents)) (client/call! :jobs)))
          ([_ id] (client/call! :job-result id nil))
          ([_ id offset] (client/call! :job-result id offset)))
   :show (fn [{:keys [ui]} found]
           (term/message! ui (if (map? found)
                               (let [{:keys [id out progress next]} found]
                                 (str (line found) "\n" (or out progress) (when next (str "\nMore: (jobs " (pr-str id) " " next ")"))))
                               (if (seq found) (str/join "\n" (map line found)) "No jobs."))))})
