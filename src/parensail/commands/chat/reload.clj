(ns parensail.commands.chat.reload
  (:require [parensail.ui.client :as client]))

(def command
  {:help "Update to the installed release and load your hooks file again. The chat, the REPL and background work go on" :lane :after
   :run (fn [_] (client/call! :update) nil)})
