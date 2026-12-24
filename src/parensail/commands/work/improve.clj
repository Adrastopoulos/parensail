(ns parensail.commands.work.improve
  (:require [clojure.string :as str]
            [parensail.duration :as duration]
            [parensail.improve :as improve]
            [parensail.session :as session]))

(def command
  {:args "N [TIME] GOAL" :required? true :lane :idle
   :help "Try up to N reviewed live improvements in --dev (default 15m total). /live save keeps them."
   :run (fn [{:keys [session start! say]} arg]
          (let [[_ count time goal] (re-matches #"(?s)(\d+)\s+(?:(\d+[smh])\s+)?(.+)" arg)]
            (if (str/blank? goal)
              (say "Usage: /improve 3 15m GOAL")
              (let [n (improve/cycles count) budget (duration/parse (or time "15m"))]
                (start! #(session/improve! session n goal budget false))))))})
