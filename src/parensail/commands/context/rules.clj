(ns parensail.commands.context.rules
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def command
  {:args "[NAME]" :help "List the rules in this workspace or read one"
   :suggest (fn [{:keys [rules]} arg] (commands/matching arg (keys rules)))
   :run (fn [{{:keys [rules operations]} :session :keys [ui say]} arg]
          (cond
            (empty? rules) (say "No rules discovered.")
            arg (term/answer! ui ((get-in operations ["rule/load" :invoke]) arg))
            :else (say (str/join "\n" (for [[id desc] rules] (str id "  " desc))))))})
