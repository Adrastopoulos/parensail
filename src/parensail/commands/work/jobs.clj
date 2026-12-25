(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]
            [parensail.client :as client]))

(def command
  {:help "Show reviewer status"
   :run (fn [{:keys [say]} _]
          (client/call! :refresh)
          (let [jobs @(:jobs @client/current)]
            (say (if (empty? jobs) "No reviewers."
                     (str/join "\n" (for [[id {:keys [model task done?]}] jobs]
                                      (str (subs id 0 8) "  " (if done? "done" "running")
                                           "  " model "  " task)))))))})
