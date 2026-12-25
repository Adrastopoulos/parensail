(ns parensail.commands.access.read
  (:require [parensail.client :as client]))

(def command
  {:repl? true :args "PATH" :required? true :lane :idle :help "Grant read access and restart the REPL"
   :run (fn [{:keys [say]} path]
          (say (str "Read-only: " (client/add-read! path) " · fresh REPL")))})
