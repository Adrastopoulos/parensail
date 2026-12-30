(ns parensail.commands.repl.cells
  (:require [parensail.ui.terminal :as term]))

(def command
  {:numbers #{0} :args "[N]" :help "Show the last N cells of the agent, up to 20 · Ctrl+O to inspect"
   :run (fn [{:keys [cells]} & [n]]
          (when-not (or (nil? n) (and (integer? n) (<= 1 n 20))) (throw (ex-info "Use a number from 1 to 20." {})))
          (vec (take-last (or n 1) @cells)))
   :show (fn [{:keys [ui]} cells]
           (when (empty? cells) (term/note! ui "No cells yet."))
           (doseq [{:keys [code result]} cells]
             (term/message! ui (str "clj  " code "\n  →  " result))))})
