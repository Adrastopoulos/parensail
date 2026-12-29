(ns parensail.commands.repl.recent
  (:require [parensail.agent.recall :as recall]
            [parensail.ui.terminal :as term]))

(def command
  {:args "[n [before]]" :help "Show the last n actions of the agent, optionally before an earlier result"
   :run (fn [{:keys [session]} & [n before]]
          (recall/recent (:messages @(:state session)) (or n 8) (if before {:before before} {})))
   :show (fn [{:keys [ui]} results]
           (if (seq results)
             (do (doseq [{:keys [index title excerpt]} results]
                   (term/trace! ui (str "  #" index "  ") title :accent)
                   (term/trace! ui "    →  " excerpt))
                 (term/note! ui (str "Earlier  (recent " (count results) " " (:index (first results)) ")")))
             (term/note! ui "No completed cells.")))})
