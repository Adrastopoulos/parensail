(ns parensail.commands.work.changes
  (:require [clojure.string :as str]
            [parensail.terminal :as term]))

(defn- item [{:keys [path line added removed command exit]}]
  (if path
    (str path ":" line "  +" added " −" removed)
    (str "exit " exit "  " command)))

(def command
  {:help "Inspect observed file edits and command exits in this conversation since opening it"
   :run (fn [{:keys [ui receipt]} _]
          (let [{:keys [items omitted since-edit?]} @receipt]
            (if (seq items)
              (term/browse! ui "Edits and commands"
                            (str (when since-edit? "No project command completed after the latest edit.\n")
                                 (when omitted (str omitted " earlier events omitted.\n"))
                                 (str/join "\n" (map item items))))
              (term/note! ui "No helper edits or project commands recorded since opening this conversation."))))})
