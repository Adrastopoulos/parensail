(ns parensail.commands.session.exit)

(def command
  {:repl? true :help "Close this session and return to the shell"
   :run (fn [_ _] :exit)})
