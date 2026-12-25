(ns parensail.commands.chat.reload
  (:require [parensail.client :as client]))

(def command
  {:help "Restart the current launcher and resume with a fresh REPL" :lane :idle
   :run (fn [{:keys [say]} _]
          (if (some (complement :done?) (vals (some-> @client/current :jobs deref)))
            (say "Agents are running. Wait for them, or use /stop, which keeps their work. Then /reload.")
            :reload))})
