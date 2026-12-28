(ns parensail.commands.session.stop
  (:require [parensail.interaction :as interaction]))

(def command
  {:repl? true :help "Cancel current and queued work, keeping this session"
   :run (fn [app] (interaction/stop! app) nil)})
