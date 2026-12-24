(ns parensail.commands.repl.repl
  (:require [parensail.session :as session]))

(def command
  {:args "FORM" :required? true :help "Evaluate Clojure directly" :lane :serial
   :run (fn [{:keys [session say]} form] (say (session/evaluate! session form)))})
