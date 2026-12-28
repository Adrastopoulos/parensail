(ns parensail.commands.chat.reload
  (:require [parensail.client :as client]))

(def command
  {:help "Restart the current launcher and resume with a fresh REPL" :lane :idle
   :run (fn [_]
          (when (some (complement :done?) (vals (some-> @client/current :jobs deref)))
            (throw (ex-info "Agents are running. Wait for them, or use (stop), which keeps their work. Then (reload)." {})))
          (client/call! :finish :reload)
          nil)})
