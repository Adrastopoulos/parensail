(ns parensail.commands.work.persist
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.duration :as duration]))

(def command
  {:args "\"2h\" \"goal\"" :required? true :lane :idle
   :help "Work unattended until finished or the time limit, with persistent reasoning if the model has it"
   :run (fn [{:keys [session start!]} limit goal]
          (when (= :ask (:mode @(:policy session))) (throw (ex-info "Unattended work requires workspace or auto mode." {})))
          (when (str/blank? goal) (throw (ex-info "Usage: (persist \"2h\" \"goal\")" {})))
          (let [budget (duration/parse limit)]
            (start! goal #(client/prompt! goal budget))
            nil))})
