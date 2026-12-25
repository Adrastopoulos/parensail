(ns parensail.commands.chat.reload)

(def command
  {:help "Restart the current launcher and resume with a fresh REPL" :lane :idle
   :run (fn [_ _] :reload)})
