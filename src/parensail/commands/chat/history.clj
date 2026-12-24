(ns parensail.commands.chat.history
  (:require [clojure.string :as str]
            [parensail.history :as history]
            [parensail.recall :as recall]
            [parensail.sessions :as sessions]
            [parensail.terminal :as term]
            [parensail.transcript :as transcript]))

(defn- select-messages [messages query]
  (if-let [[_ n] (and query (re-matches #"#([0-9]+)" query))]
    [(recall/read-message messages (parse-long n))]
    (if query (recall/search messages query) (transcript/latest messages 20))))

(def command
  {:args "ID [#N or TEXT]" :required? true :lane :inspect
   :help "View another chat locally without switching or sending it to the model"
   :suggest (fn [{:keys [recent]} arg]
              (when (and recent (not (str/includes? arg " ")))
                (let [items (sessions/matching (recent) arg)]
                  (map (fn [item label] [(:id item) (sessions/describe item) {:label label}])
                       items (sessions/labels items)))))
   :run (fn [{:keys [ui settings say]} arg]
          (if-not (:save? settings)
            (say "Session history is disabled.")
            (let [[selector query] (str/split arg #"\s+" 2)
                  {:keys [id messages]} (history/read-snapshot settings selector)
                  items (select-messages messages query)]
              (if (seq items)
                (term/browse! ui (str "Chat " (subs id 0 8) " · local only")
                              (str/join "\n\n" (for [{:keys [index role content excerpt]} items]
                                                 (str "#" index "  " role "\n" (or content excerpt)))))
                (term/note! ui "No matching messages.")))))})
