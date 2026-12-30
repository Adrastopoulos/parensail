(ns parensail.commands.access.setup
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:help "Add a model service, change the model of new chats, sign in again or remove a service"
   :run (fn [{:keys [start! bench busy?]}]
          (let [{:keys [text change?]} (client/call! :setup)]
            (when change?
              (start! "(setup)" (fn [] (client/call! :use-service) ((:forget! bench)))))
            (when text (str text (when (and change? busy?) " This chat changes after this turn.")))))
   :show (fn [{:keys [ui]} text] (when text (term/note! ui text)))})
