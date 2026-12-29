(ns parensail.commands.session.stop
  (:require [parensail.ui.interaction :as interaction]))

(def command
  {:repl? true :help "Stop the turn, what waits and everything in the background. Esc stops only the turn"
   :run (fn [app] (interaction/stop! app) nil)})
