(ns parensail.commands.repl.last
  (:require [parensail.terminal :as term]))

(def command
  {:args "[N]" :help "Print the last N cells, up to 20 · Ctrl+O to inspect"
   :run (fn [{:keys [ui cells say]} arg]
          (let [n (if arg (parse-long arg) 1)]
            (cond
              (not (and n (<= 1 n 20))) (say "Usage: /last [1–20]")
              (empty? @cells) (term/note! ui "No cells yet.")
              :else (doseq [{:keys [code result]} (take-last n @cells)]
                      (say (str "  clj  " code "\n    →  " result))))))})
