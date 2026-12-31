(ns parensail.commands.repl.trace
  (:require [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(def ^:private modes ["quiet" "compact" "full"])

(def command
  {:args "[:quiet|:compact|:full]" :help "Change live detail, or press Ctrl+T to cycle" :echo-on-run? true
   :suggest (fn [_ part] (commands/matching part (map keyword modes)))
   :run (fn ([{:keys [trace]}] @trace)
          ([{:keys [trace]} mode]
           (cond
             (= "cycle" mode) (swap! trace #(get modes (inc (.indexOf ^java.util.List modes %)) (first modes)))
             (some #{mode} modes) (reset! trace mode)
             :else (throw (ex-info "Use (trace :quiet), (trace :compact) or (trace :full)." {})))))
   :show (fn [{:keys [ui]} mode] (term/note! ui (str "Trace: " mode)))})
