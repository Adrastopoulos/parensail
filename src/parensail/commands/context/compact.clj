(ns parensail.commands.context.compact
  (:require [parensail.ui.client :as client]))

(def command
  {:rest 0 :args "[INSTRUCTIONS]"
   :help "Replace the conversation with a summary for the model now, optionally with what it must keep"
   ;; It waits for the end of a turn, as a message does.
   :run (fn [{:keys [start!]} & [instructions]]
          (start! "/compact" #(client/compact! instructions))
          nil)})
