(ns parensail.commands.chat.new)

(def command
  {:help "Start a new conversation" :lane :idle
   :run (fn [{:keys [switch!]} _] (switch! nil))})
