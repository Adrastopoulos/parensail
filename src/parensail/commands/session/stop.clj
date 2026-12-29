(ns parensail.commands.session.stop
  (:require [parensail.ui.interaction :as interaction]))

(def command
  {:repl? true :help "Cancel current and queued work, keeping this session and your definitions"
   :run (fn [app] (interaction/stop! app) nil)})
