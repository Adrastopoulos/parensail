(ns parensail.commands.chat.history
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.agent.recall :as recall]
            [parensail.session.sessions :as sessions]
            [parensail.ui.terminal :as term]
            [parensail.session.transcript :as transcript]))

(defn- select-messages [messages what]
  (cond (nil? what) (transcript/latest messages 20)
        (integer? what) [(recall/read-message messages what)]
        :else (recall/search messages what)))

(def command
  {:args "id [n|\"text\"]" :required? true
   :help "View another chat without switching to it"
   :suggest (fn [{:keys [recent]} part]
              (when recent
                (let [items (sessions/matching (recent) part)]
                  (map (fn [item label] [(:id item) (sessions/describe item) {:label label}])
                       items (sessions/labels items)))))
   :run (fn [{:keys [settings]} selector & [what]]
          (when-not (:save? settings) (throw (ex-info "Session history is disabled." {})))
          (let [{:keys [id messages]} (client/read-chat selector)]
            {:id id :messages (vec (select-messages messages what))}))
   :show (fn [{:keys [ui]} {:keys [id messages]}]
           (if (seq messages)
             (term/browse! ui (str "Chat " (subs id 0 8) " · local only")
                           (str/join "\n\n" (for [{:keys [index role content excerpt]} messages]
                                              (str "#" index "  " role "\n" (or content excerpt)))))
             (term/note! ui "No matching messages.")))})
