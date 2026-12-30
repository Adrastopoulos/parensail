(ns parensail.commands.work.goal
  (:require [parensail.commands :as commands]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:args "[\"text\" [{:check \"command\" :turns n :hours n}]|:pause|:resume|:clear]" :beside? true
   :help "Work toward a goal until it is reached. Esc pauses it"
   :suggest (fn [_ part] (commands/matching part [:pause :resume :clear]))
   :run (fn ([_] (client/call! :goal :show))
          ([_ text] (if (#{"pause" "resume" "clear"} text)
                      (client/call! :goal (keyword text))
                      (client/call! :goal :start text {})))
          ([_ text options]
           (when-not (and (map? options) (every? #{:check :turns :hours} (keys options)))
             (throw (ex-info "Goal options are :check, :turns and :hours." {})))
           (client/call! :goal :start text options)))
   :show (fn [{:keys [ui]} text] (term/note! ui text))})
