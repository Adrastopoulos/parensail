(ns parensail.commands.session.quit
  (:require [parensail.ui.client :as client]))

(def command
  {:repl? true :help "Close this session and return to the shell"
   :run (fn [_] (client/call! :finish :exit) nil)})
