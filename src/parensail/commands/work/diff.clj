(ns parensail.commands.work.diff
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:rest 0 :args "[PATH]" :help "Show tracked edits and new files, or inspect one file"
   :run (fn [_ & [path]] (client/call! :diff path))
   :show (fn [{:keys [ui]} {:keys [patch untracked]}]
           (when (and (str/blank? patch) (empty? untracked)) (term/note! ui "No changes."))
           (when (seq patch) (term/diff! ui patch))
           (doseq [file (take 30 untracked)] (term/trace! ui "  new  " file :good))
           (when (> (count untracked) 30) (term/note! ui (str "… " (- (count untracked) 30) " more"))))})
