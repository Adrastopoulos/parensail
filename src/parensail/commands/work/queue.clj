(ns parensail.commands.work.queue
  (:require [parensail.ui.client :as client]
            [parensail.ui.interaction :as interaction]
            [parensail.ui.terminal :as term]))

(def command
  {:rest 0 :args "[MESSAGE]" :help "Queue a follow-up · Ctrl+Q to queue, Alt+Up to edit" :echo-on-run? true
   :run (fn ([app] (mapv #(select-keys % [:kind :label]) (interaction/queue app)))
          ([{:keys [ui] :as app} message]
           (interaction/enqueue! app message :follow-up #(do (term/echo! ui message) (client/prompt! message)))
           nil))
   :show (fn [{:keys [ui]} items]
           (cond (nil? items) nil
                 (empty? items) (term/note! ui "Queue empty.")
                 :else (doseq [{:keys [label kind]} items]
                         (term/trace! ui (if (= "steer" kind) "  Waits  " "  Next   ") label))))})
