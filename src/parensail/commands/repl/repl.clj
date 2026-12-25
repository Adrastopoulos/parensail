(ns parensail.commands.repl.repl
  (:require [parensail.client :as client]))

(def command
  {:args "FORM" :required? true :help "Evaluate Clojure directly" :lane :serial
   :run (fn [{:keys [say]} form] (say (client/evaluate! form)))})
