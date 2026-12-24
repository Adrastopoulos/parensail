(ns parensail.commands.work.jobs
  (:require [clojure.string :as str]))

(def command
  {:help "Show reviewer status"
   :run (fn [{:keys [session say]} _]
          (let [jobs @(:jobs session)]
            (say (if (empty? jobs) "No reviewers."
                     (str/join "\n" (for [[id {:keys [model task job]}] jobs]
                                      (str (subs id 0 8) "  " (if (realized? job) "done" "running")
                                           "  " model "  " task)))))))})
