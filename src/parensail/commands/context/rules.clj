(ns parensail.commands.context.rules
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(def command
  {:args "[NAME]" :help "List the rules in this workspace or read one"
   :suggest (fn [{:keys [rules]} part] (commands/matching part (keys rules)))
   :run (fn ([{:keys [session]}] (mapv (fn [[id text]] {:name id :description text}) (:rules session)))
          ([{:keys [session]} id]
           ((get-in session [:operations "rule/load" :invoke]) id)))
   :show (fn [{:keys [ui]} found]
           (cond
             (string? found) (term/answer! ui found)
             (empty? found) (term/note! ui "No rules discovered.")
             :else (term/message! ui (str/join "\n" (map (fn [{:keys [name description]}] (str name "  " description)) found)))))})
