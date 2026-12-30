(ns parensail.commands.chat.btw
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:rest 0 :args "QUESTION" :required? true :beside? true
   :help "Ask on the side, also while the agent works. It knows the conversation, which stays unchanged"
   :run (fn [_ question] (client/call! :aside question))
   :show (fn [{:keys [ui args]} answer]
           (term/note! ui (str "Side question · " (first args)))
           (term/message! ui answer))})
