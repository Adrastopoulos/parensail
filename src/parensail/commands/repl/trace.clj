(ns parensail.commands.repl.trace
  (:require [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def ^:private modes ["quiet" "compact" "full"])

(def command
  {:args "[quiet|compact|full]" :help "Change live detail, or press Ctrl+T to cycle"
   :suggest (fn [_ arg] (commands/matching arg modes))
   :run (fn [{:keys [ui trace registry]} mode]
          (cond
            (= mode :cycle) (swap! trace #(get modes (inc (.indexOf ^java.util.List modes %)) (first modes)))
            (some #{mode} modes) (reset! trace mode)
            mode (throw (ex-info (commands/help registry "trace") {})))
          (term/note! ui (str "Trace: " @trace)))})
