(ns parensail.commands.chat.resume
  (:require [parensail.sessions :as sessions]
            [parensail.history :as history]))

(def command
  {:args "[ID or title]"
   :help "List or filter saved sessions from all directories; arrows select, Enter opens here"
   :lane :setting-idle
   :suggest (fn [{:keys [recent]} arg]
              (when recent
                (let [items (sessions/matching (recent) arg)]
                  (map (fn [item label]
                         [(:id item) (sessions/describe item) {:replace-argument? true :label label}])
                       items (sessions/labels items)))))
   :run (fn [{:keys [settings say switch!]} arg]
          (cond
            (not (:save? settings)) (say "Session history is disabled.")
            arg (switch! arg)
            :else (say (sessions/listing (take 20 (history/all-recent settings))))))})
