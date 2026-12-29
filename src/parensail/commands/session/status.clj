(ns parensail.commands.session.status
  (:require [clojure.string :as str]
            [parensail.session.activity :as activity]
            [parensail.commands.access.permissions :as permissions]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.terminal :as term])
  (:import [java.util Locale]))

(defn- work [meter]
  (let [{:keys [provider tool approval requests cells] :or {provider 0 tool 0 approval 0 cells 0 requests 0}}
        (activity/snapshot meter)]
    (when (pos? requests)
      (str "Work: " (term/duration (+ provider tool))
           " · model " (term/duration provider) " (" requests (if (= requests 1) " call)" " calls)")
           " · tools " (term/duration tool) " (" cells (if (= cells 1) " cell)" " cells)")
           (when (pos? approval) (str "\nWaiting for approval: " (term/duration approval)))))))

(defn- tokens [{:keys [input output cache-read]}]
  (str (ribbon/tokens input) " input"
       (when cache-read (str " (" (ribbon/percent cache-read input) "% from the cache)"))
       (when output (str " · " (ribbon/tokens output) " output"))))

(defn- price [{:keys [cost requests priced]}]
  (when cost
    (str (String/format Locale/ROOT "$%.2f" (object-array [(/ cost 1e6)])) " at list prices"
         (when (< (or priced 0) requests) (str ", for " (or priced 0) " of " requests " calls")))))

(defn- spent [meter]
  (let [{:keys [helpers] :as own} (activity/snapshot meter)]
    (not-empty
     (str/join "\n" (remove nil? [(when (:input own) (str "Tokens: " (tokens own)))
                                  (some->> (price own) (str "Cost: "))
                                  (when (:input helpers)
                                    (str "Helper agents: " (str/join " · " (remove nil? [(tokens helpers) (price helpers)]))))])))))

(defn- facts [{:keys [id state store meter settings hooks] :as session} active? trace]
  (let [{:keys [model effort interrupted? messages pending]} @state
        work (work meter)
        spent (spent meter)]
    (cond-> {:session id :saved (boolean store) :workspace (:workspace settings) :permissions (permissions/facts session)
             :turns (+ (if pending 1 0) (count (filter #(= "user" (:role %)) messages)))}
      model (assoc :model model)
      effort (assoc :effort effort)
      trace (assoc :trace trace)
      (seq hooks) (assoc :hooks hooks)
      work (assoc :work work)
      spent (assoc :spent spent)
      (or active? interrupted?) (assoc :state (if active? "active" "unfinished")))))

(def command
  {:repl? true :help "Show workspace, model, permissions and activity"
   :run (fn [{:keys [session busy? trace direct? bench]}]
          ((:workspace! bench))
          (facts session busy? (when-not direct? @trace)))
   :show (fn [{:keys [ui]} {:keys [session saved workspace permissions turns model effort trace work spent state hooks]}]
           (term/prose! ui (str (when model (str "Model: " model (when effort (str " · " effort)) "\n"))
                                "Session: " session (when-not saved " (not saved)") " · " turns (if (= turns 1) " turn" " turns")
                                (when state (str " · " state)) (when work (str "\n" work)) (when spent (str "\n" spent))
                                "\n" (permissions/text permissions)
                                (when (seq hooks) (str "\nYour hooks: " (str/join ", " hooks)))
                                (when trace (str "\nTrace: " trace))
                                "\nWorkspace: " workspace)))})
