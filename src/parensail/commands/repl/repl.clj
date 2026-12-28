(ns parensail.commands.repl.repl
  (:require [parensail.client :as client]))

(def command
  {:args "FORM" :required? true :help "Run Clojure in the workspace REPL · a line that starts with ( does the same" :lane :serial
   :run (fn [{:keys [say]} form] (say (str "→  " (client/evaluate! form))))})
