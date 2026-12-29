(ns parensail.commands.work.changes
  (:require [parensail.ui.terminal :as term]
            [parensail.ui.views :as views]))

(def command
  {:help "Inspect observed file edits and command exits in this conversation since opening it"
   :run (fn [{:keys [receipt]}] (update @receipt :items vec))
   :show (fn [{:keys [ui]} {:keys [items omitted since-edit?]}]
           (if (seq items)
             (term/browse! ui (views/changes-heading items omitted)
                           (str (when since-edit? "No project command completed after the latest edit.\n")
                                (when omitted (str omitted " earlier event" (when-not (= 1 omitted) "s")
                                                   " omitted. Counts cover the events below.\n"))
                                (views/change-list items)))
             (term/note! ui "No helper edits or project commands recorded since opening this conversation.")))})
