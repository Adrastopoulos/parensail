(ns parensail.commands.context.recall
  (:require [parensail.agent.recall :as recall]
            [parensail.ui.terminal :as term]))

(def command
  {:args "n|\"text\" [before]" :required? true
   :help "Read message n of this conversation, or search it, optionally before a message"
   :run (fn [{:keys [session]} what & [before]]
          (let [messages (:messages @(:state session))]
            (if (integer? what)
              (recall/read-message messages what)
              (recall/search messages what (if before {:before before} {})))))
   :show (fn [{:keys [ui]} found]
           (if (map? found)
             (let [{:keys [index role content]} found]
               (term/note! ui (str "#" index "  " role))
               (if (= role "assistant") (term/answer! ui content) (term/message! ui content)))
             (do (doseq [{:keys [index role excerpt]} found]
                   (term/prose! ui (str "#" index "  " role "  " excerpt)))
                 (cond (empty? found) (term/note! ui "No matches in this conversation.")
                       (= 10 (count found)) (term/note! ui (str "Search earlier  (recall \"text\" " (:index (peek found)) ")"))))))})
