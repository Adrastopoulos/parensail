(ns parensail.commands.repl.recent
  (:require [parensail.recall :as recall]
            [parensail.terminal :as term]))

(def command
  {:args "[N] [#BEFORE]" :help "Show numbered actions, optionally before an earlier result"
   :run (fn [{:keys [ui session]} arg]
          (let [[_ number cursor] (re-matches #"(\d+)?(?:\s*#(\d+))?" (or arg ""))
                n (if number (parse-long number) 8)
                options (if cursor {:before (parse-long cursor)} {})]
            (when (and arg (not number) (not cursor))
              (throw (ex-info "Use /recent [N] [#BEFORE]." {})))
            (let [results (recall/recent (:messages @(:state session)) n options)]
              (if (seq results)
                (doseq [{:keys [index title excerpt]} results]
                  (term/trace! ui (str "  #" index "  ") title :accent)
                  (term/trace! ui "    →  " excerpt))
                (term/note! ui "No completed cells."))
              (when (= n (count results))
                (term/note! ui (str "Earlier  /recent " n " #" (:index (first results))))))))})
