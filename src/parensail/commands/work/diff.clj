(ns parensail.commands.work.diff
  (:require [clojure.string :as str]
            [parensail.project :as project]
            [parensail.terminal :as term]))

(def command
  {:args "[PATH]" :help "Show tracked edits and new files, or inspect one file" :lane :inspect
   :run (fn [{:keys [ui settings]} path]
          (let [{:keys [patch untracked]} (project/diff (:workspace settings) path)]
            (when (and (str/blank? patch) (empty? untracked)) (term/note! ui "No changes."))
            (when (seq patch) (term/diff! ui patch))
            (doseq [file (take 30 untracked)] (term/trace! ui "  new  " file "32"))
            (when (> (count untracked) 30) (term/note! ui (str "  … " (- (count untracked) 30) " more")))))})
