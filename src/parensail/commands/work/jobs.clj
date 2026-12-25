(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]
            [parensail.client :as client]))

(def command
  {:help "Show the agents that this session started"
   :run (fn [{:keys [say]} _]
          (client/call! :refresh)
          (let [jobs @(:jobs @client/current)]
            (say (if (empty? jobs) "No agents."
                     (str/join "\n" (for [[id {:keys [model task write? done? requests doing]}] jobs]
                                      (str (subs id 0 8) "  " (if done? "done" (str "step " (or requests 0) (when doing (str " · " doing))))
                                           "  " (if write? "writes" "reads") "  " model
                                           "\n    " (first (str/split-lines task)))))))))})
