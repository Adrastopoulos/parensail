(ns parensail.commands.session.status
  (:require [parensail.session.activity :as activity]
            [parensail.commands.access.permissions :as permissions]
            [parensail.ui.terminal :as term]))

(defn- work [meter]
  (let [{:keys [provider tool approval requests cells] :or {provider 0 tool 0 approval 0 cells 0 requests 0}}
        (activity/snapshot meter)]
    (when (pos? requests)
      (str "Work: " (term/duration (+ provider tool))
           " · model " (term/duration provider) " (" requests (if (= requests 1) " call)" " calls)")
           " · tools " (term/duration tool) " (" cells (if (= cells 1) " cell)" " cells)")
           (when (pos? approval) (str "\nWaiting for approval: " (term/duration approval)))))))

(defn- facts [{:keys [id state store meter settings] :as session} active? trace]
  (let [{:keys [model effort interrupted? messages pending]} @state
        work (work meter)]
    (cond-> {:session id :saved (boolean store) :workspace (:workspace settings) :permissions (permissions/facts session)
             :turns (+ (if pending 1 0) (count (filter #(= "user" (:role %)) messages)))}
      model (assoc :model model)
      effort (assoc :effort effort)
      trace (assoc :trace trace)
      work (assoc :work work)
      (or active? interrupted?) (assoc :state (if active? "active" "unfinished")))))

(def command
  {:repl? true :help "Show workspace, model, permissions and activity"
   :run (fn [{:keys [session busy? trace direct? bench]}]
          ((:workspace! bench))
          (facts session busy? (when-not direct? @trace)))
   :show (fn [{:keys [ui]} {:keys [session saved workspace permissions turns model effort trace work state]}]
           (term/prose! ui (str (when model (str "Model: " model (when effort (str " · " effort)) "\n"))
                                "Session: " session (when-not saved " (not saved)") " · " turns (if (= turns 1) " turn" " turns")
                                (when state (str " · " state)) (when work (str "\n" work))
                                "\n" (permissions/text permissions)
                                (when trace (str "\nTrace: " trace))
                                "\nWorkspace: " workspace)))})
