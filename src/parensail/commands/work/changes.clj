(ns parensail.commands.work.changes
  (:require [clojure.string :as str]
            [parensail.terminal :as term]))

(defn- item [{:keys [path line added removed command exit]}]
  (if path
    (str path ":" line "  +" added " −" removed)
    (str "exit " exit "  " command)))

(defn- counted [n noun]
  (str n " " noun (when-not (= 1 n) "s")))

(defn- heading [items omitted]
  ;; Lead with the retained fraction so it survives a narrow terminal.
  (let [shown (count items)
        exits (keep :exit items)]
    (str (if omitted (str "Last " shown "/" (+ shown omitted)) "Changes")
         " · " (counted (count (into #{} (keep :path) items)) "file")
         " · " (counted (count exits) "command")
         " · " (count (remove zero? exits)) " nonzero")))

(def command
  {:help "Inspect observed file edits and command exits in this conversation since opening it"
   :run (fn [{:keys [ui receipt]} _]
          (let [{:keys [items omitted since-edit?]} @receipt]
            (if (seq items)
              (term/browse! ui (heading items omitted)
                            (str (when since-edit? "No project command completed after the latest edit.\n")
                                 (when omitted (str (counted omitted "earlier event") " omitted. Counts cover the events below.\n"))
                                 (str/join "\n" (map item items))))
              (term/note! ui "No helper edits or project commands recorded since opening this conversation."))))})
