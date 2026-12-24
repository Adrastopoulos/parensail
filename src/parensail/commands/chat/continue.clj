(ns parensail.commands.chat.continue)

(def command
  {:help "Continue interrupted work"
   :run (fn [{:keys [session say start! busy?]} _]
          (let [{:keys [pending interrupted?]} @(:state session)]
            (cond
              busy? (say "Already running.")
              (not interrupted?) (say "No interrupted turn.")
              :else (start! #((:prompt! session) (or pending "Continue the interrupted task. Check current state first."))))))})
