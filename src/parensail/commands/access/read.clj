(ns parensail.commands.access.read
  (:require [parensail.session :as session]))

(def command
  {:repl? true :args "PATH" :required? true :lane :idle :help "Grant read access and restart the REPL"
   :run (fn [{:keys [session say]} path]
          (say (str "Read-only: " (session/add-read! session path) " · fresh REPL")))})
