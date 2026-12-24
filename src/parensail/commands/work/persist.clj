(ns parensail.commands.work.persist
  (:require [clojure.string :as str]
            [parensail.duration :as duration]
            [parensail.session :as session]))

(def command
  {:args "TIME GOAL" :required? true :help "Work unattended until finished or the time limit (e.g. 2h)" :lane :idle
   :run (fn [{:keys [session say start!]} arg]
          (let [[limit goal] (when arg (str/split arg #"\s+" 2))]
            (cond
              (= :ask (:mode @(:policy session))) (say "Unattended work requires workspace or auto mode.")
              (str/blank? goal) (say "Usage: /persist 2h GOAL")
              :else (let [budget (duration/parse limit)] (start! #(session/prompt! session goal budget))))))})
