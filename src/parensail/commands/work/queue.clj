(ns parensail.commands.work.queue
  (:require [parensail.client :as client]
            [parensail.interaction :as interaction]
            [parensail.terminal :as term]))

(def command
  {:args "[MESSAGE]" :help "Queue a follow-up · Ctrl+Q to queue, Alt+Up to edit" :echo-on-run? true
   :run (fn [{:keys [ui say] :as app} message]
          (if message
            (interaction/enqueue! app message :follow-up
                                  #(do (term/echo! ui message) (client/prompt! message)))
            (let [items (interaction/queue app)]
              (if (empty? items) (say "Queue empty.")
                  (doseq [{:keys [label kind]} items]
                    (term/trace! ui (if (= :steer kind) "  Steer  " "  Next   ") label))))))})
