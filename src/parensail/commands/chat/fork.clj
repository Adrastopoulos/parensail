(ns parensail.commands.chat.fork)

(def command
  {:help "Branch this conversation with a fresh REPL and independent history" :lane :idle
   :run (fn [{:keys [switch!]}] (switch! :fork) nil)})
