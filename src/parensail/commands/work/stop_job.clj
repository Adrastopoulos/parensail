(ns parensail.commands.work.stop-job
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :args "id" :required? true :help "Stop one background job"
   :run (fn [_ id] (client/call! :stop-job id))
   :show (fn [{:keys [ui]} {:keys [id label]}] (term/note! ui (str "Stopped " id "  " label)))})
