(ns parensail.commands.chat.fork
  (:require [parensail.commands :as commands]))

(def command
  {:help "Branch this conversation with a fresh REPL and independent history" :lane :idle
   :run (fn [{:keys [switch! registry say]} arg]
          (if arg (say (commands/help registry "fork")) (switch! :fork)))})
