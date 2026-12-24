(ns parensail.commands.chat.resume
  (:require [parensail.sessions :as sessions]
            [parensail.history :as history]))

(def command
  {:args "[ID or title]" :help "List or filter workspace sessions; arrows select, Enter opens" :lane :setting-idle
   :suggest (fn [{:keys [recent]} arg]
              (when recent
                (for [item (sessions/matching (recent) arg)]
                  [(:id item) (sessions/describe item) {:replace-argument? true :label (subs (:id item) 0 8)}])))
   :run (fn [{:keys [settings say switch!]} arg]
          (cond
            (not (:save? settings)) (say "Session history is disabled.")
            arg (switch! arg)
            :else (say (sessions/listing (take 20 (history/recent settings))))))})
