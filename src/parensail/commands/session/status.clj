(ns parensail.commands.session.status
  (:require [parensail.terminal :as term]
            [parensail.activity :as activity]
            [parensail.commands.access.permissions :as permissions]))

(defn- work [meter]
  (let [{:keys [provider tool approval requests cells] :or {provider 0 tool 0 approval 0 cells 0 requests 0}}
        (activity/snapshot meter)]
    (when (pos? requests)
      (str "\nWork: " (term/duration (+ provider tool))
           " · model " (term/duration provider) " (" requests (if (= requests 1) " call)" " calls)")
           " · tools " (term/duration tool) " (" cells (if (= cells 1) " cell)" " cells)")
           (when (pos? approval) (str "\nWaiting for approval: " (term/duration approval)))))))

(defn- summary [{:keys [id state store meter] :as session} active?]
  (let [{:keys [model effort interrupted? messages pending]} @state
        turns (+ (if pending 1 0) (count (filter #(= "user" (:role %)) messages)))]
    (str (when model (str "Model: " model (when effort (str " · " effort)) "\n"))
         "Session: " (if store (subs id 0 8) "not saved") " · " turns (if (= turns 1) " turn" " turns")
         (cond active? " · active" interrupted? " · unfinished") (work meter)
         "\n" (permissions/summary session))))

(def command
  {:repl? true :help "Show workspace, model, permissions and activity"
   :run (fn [{:keys [ui session busy? trace direct? settings bench]} _]
          ((:workspace! bench))
          (term/prose! ui (str (summary session busy?) (when-not direct? (str "\nTrace: " @trace))))
          (term/prose! ui (str "Workspace: " (:workspace settings))))})
