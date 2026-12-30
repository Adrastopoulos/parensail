(ns parensail.commands.context.skills
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(def command
  {:args "[NAME]" :help "List the skills in this workspace or read one"
   :suggest (fn [{:keys [skills]} part] (commands/matching part (keys skills)))
   :run (fn ([{:keys [session]}] (mapv (fn [[id text]] {:name id :description text}) (:skills session)))
          ([{:keys [session]} id]
           (str/replace-first ((get-in session [:operations "skill/load" :invoke]) id) #"(?s)\A---\r?\n.*?\r?\n---(?:\r?\n|$)" "")))
   :show (fn [{:keys [ui]} found]
           (cond
             (string? found) (term/answer! ui found)
             (empty? found) (term/note! ui "No skills discovered.")
             :else (term/message! ui (str/join "\n" (map (fn [{:keys [name description]}] (str name "  " description)) found)))))})
