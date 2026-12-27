(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]
            [parensail.client :as client]))

(defn- summary [{:keys [id label state outcome exit]}]
  (str id "  " (name (or outcome state)) (when exit (str " (exit " exit ")")) "  " label))

(defn- listing []
  (let [background (client/call! :jobs)
        agents (for [[id {:keys [model task write? done? requests doing]}] @(:jobs @client/current)]
                 (str (subs id 0 8) "  " (if done? "done" (str "step " (or requests 0) (when doing (str " · " doing))))
                      "  " (if write? "writes" "reads") "  " model "\n    " (first (str/split-lines task))))]
    (if-let [rows (seq (concat agents (map summary background)))] (str/join "\n" rows) "No jobs.")))

(def command
  {:help "Show agents, commands and watches. Read a job's output or stop it."
   :args "[ID [OFFSET] | stop ID]" :repl? true
   :run (fn [{:keys [say]} arg]
          (let [[id more extra] (when arg (str/split arg #"\s+" 3))]
            (cond
              (nil? id) (say (listing))
              (or extra (and (= id "stop") (not more))) (say "Use /jobs [ID [OFFSET] | stop ID].")
              (= id "stop") (say (summary (client/call! :stop-job more)))
              :else (let [{:keys [out progress next] :as result} (client/call! :job-result id (if more (parse-long more) 0))]
                      (say (str (summary result) "\n" (or out progress) (when next (str "\nMore: /jobs " id " " next))))))))})
