(ns parensail.commands.chat.continue
  (:require [parensail.client :as client]))

(def command
  {:help "Continue interrupted work"
   :run (fn [{:keys [session say start! busy?]} _]
          (let [{:keys [pending pending-images interrupted?]} @(:state session)]
            (cond
              busy? (say "Already running.")
              (not interrupted?) (say "No interrupted turn.")
              :else (start! #(client/prompt! (cond
                                               (seq pending-images) {:content pending :images pending-images}
                                               pending pending
                                               :else "Continue the interrupted task. Check current state first."))))))})
