(ns parensail.commands.chat.resume
  (:require [parensail.ui.client :as client]
            [parensail.session.sessions :as sessions]
            [parensail.ui.terminal :as term]))

(def command
  {:rest 0 :args "[ID|TITLE]"
   :help "List or filter saved sessions from all directories; arrows select, Enter opens here"
   :lane :setting-idle
   :suggest (fn [{:keys [recent]} part]
              (when recent
                (let [items (sessions/matching (recent) part)]
                  (map (fn [item label] [(:id item) (sessions/describe item) {:label label}])
                       items (sessions/labels items)))))
   :run (fn ([{:keys [settings]}]
             (when-not (:save? settings) (throw (ex-info "Session history is disabled." {})))
             (vec (take 20 (client/chats))))
          ([{:keys [switch!]} selector] (switch! selector) nil))
   :show (fn [{:keys [ui]} chats] (when chats (term/message! ui (sessions/listing chats))))})
