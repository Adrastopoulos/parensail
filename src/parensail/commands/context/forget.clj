(ns parensail.commands.context.forget
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:args "ID" :required? true :help "Remove one fact from memory"
   :run (fn [_ id] (client/call! :forget-memory id) id)
   :show (fn [{:keys [ui]} id] (term/note! ui (str "Removed " id ".")))})
