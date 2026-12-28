(ns parensail.commands.chat.new-chat)

(def command
  {:help "Start a new conversation" :lane :idle
   :run (fn [{:keys [switch!]}] (switch! nil) nil)})
