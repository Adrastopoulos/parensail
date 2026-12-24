(ns parensail.commands.context.skills
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def command
  {:args "[NAME]" :help "List available skills or inspect one locally"
   :suggest (fn [{:keys [skills]} arg] (commands/matching arg (keys skills)))
   :run (fn [{{:keys [skills operations]} :session :keys [ui say]} arg]
          (cond
            (empty? skills) (say "No skills discovered.")
            arg (term/answer! ui (str/replace-first ((get-in operations ["skill/load" :invoke]) arg)
                                                    #"(?s)\A---\r?\n.*?\r?\n---(?:\r?\n|$)" ""))
            :else (say (str/join "\n" (map (fn [[id desc]] (str id "  " desc)) skills)))))})
