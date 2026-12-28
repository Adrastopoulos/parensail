(ns parensail.commands.chat.continue
  (:require [parensail.client :as client]))

(def command
  {:help "Continue interrupted work"
   :run (fn [{:keys [session start! busy?]}]
          (let [{:keys [pending pending-images interrupted?]} @(:state session)]
            (cond
              busy? (throw (ex-info "Already running." {}))
              (not interrupted?) (throw (ex-info "No interrupted turn." {}))
              :else (start! "Continue"
                            #(client/prompt! (cond
                                               (seq pending-images) {:content pending :images pending-images}
                                               pending pending
                                               :else "Continue the interrupted task. Check current state first."))))
            nil))})
