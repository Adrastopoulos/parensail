(ns parensail.commands.work.changes
  (:require [parensail.live :as live]
            [parensail.terminal :as term]
            [parensail.views :as views]))

(def command
  {:help "Inspect observed file edits and command exits in this conversation since opening it"
   :lane :inspect
   :run (fn [{:keys [ui receipt session]} _]
          (let [{:keys [items omitted since-edit?]} @receipt]
            (if (seq items)
              (term/browse! ui (live/render (:live session) #'views/changes-heading items omitted)
                            (str (when since-edit? "No project command completed after the latest edit.\n")
                                 (when omitted (str omitted " earlier event" (when-not (= 1 omitted) "s")
                                                    " omitted. Counts cover the events below.\n"))
                                 (live/render (:live session) #'views/change-list items)))
              (term/note! ui "No helper edits or project commands recorded since opening this conversation."))))})
