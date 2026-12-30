(ns parensail.commands.repl.recent
  (:require [parensail.agent.recall :as recall]
            [parensail.ui.terminal :as term]))

(def command
  {:numbers #{0 1} :args "[N [BEFORE]]" :help "Show the last N actions of the agent, optionally before an earlier result"
   :run (fn [{:keys [session]} & [n before]]
          (recall/recent (:messages @(:state session)) (or n 8) (if before {:before before} {})))
   :show (fn [{:keys [ui]} results]
           (if (seq results)
             (do (doseq [{:keys [index title excerpt]} results]
                   (term/trace! ui (str "  #" index "  ") title :accent)
                   (term/trace! ui "    →  " excerpt))
                 (term/note! ui (str "Earlier  /recent " (count results) " " (:index (first results)))))
             (term/note! ui "No completed cells.")))})
