(ns parensail.commands.access.allow-read
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :args "PATH" :rest 0 :required? true :lane :idle :help "Grant read access and restart the REPL"
   :run (fn [_ path] (client/call! :add-read path))
   :show (fn [{:keys [ui]} path] (term/note! ui (str "Read-only: " path " · fresh REPL")))})
