(ns parensail.commands.chat.continue
  (:require [parensail.ui.client :as client]))

(def command
  {:help "Continue interrupted work"
   :run (fn [{:keys [session start! busy?]}]
          (let [{:keys [interrupted?]} @(:state session)]
            (cond
              busy? (throw (ex-info "Already running." {}))
              (not interrupted?) (throw (ex-info "No interrupted turn." {}))
              :else (start! "Continue" #(client/continue! nil)))
            nil))})
