(ns parensail.commands.access.deny
  (:require [parensail.commands :as commands]
            [parensail.interaction :as interaction]))

(def command
  {:repl? true :approval? true :args "ID" :required? true :help "Deny a request"
   :suggest (fn [{:keys [pending]} part] (when pending (commands/matching part [pending])))
   :run (fn [{:keys [pending say]} id]
          (when-not (and id (interaction/decide! pending id false)) (say "No matching request.")))})
