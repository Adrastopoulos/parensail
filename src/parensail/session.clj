(ns parensail.session
  "A conversation owns its worker, permissions and jobs. Clients supply :event!
  and :approve, and serialize turns; interrupt the calling thread to cancel."
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.capabilities :as capabilities]
            [parensail.guidance :as guidance]
            [parensail.history :as history]
            [parensail.mcp :as mcp]
            [parensail.permissions :as permissions]
            [parensail.repl.host :as repl]
            [parensail.review :as review]
            [parensail.sandbox :as sandbox])
  (:import [java.io Closeable]
           [java.time Duration]))

(defn- checkpoint! [{:keys [state store]} changes]
  (let [snapshot (swap! state merge changes)]
    (when store (history/save! store snapshot))))

(defn set-model! [session model]
  (checkpoint! session {:model model}))

(defn set-effort! [session effort]
  (checkpoint! session {:effort effort}))

(defn- stop-worker! [worker]
  (when-let [^Closeable process (first (reset-vals! worker nil))]
    (.close process)))

(defn- worker! [{:keys [settings worker operations state paths]}]
  (or @worker
      (let [{:keys [workspace read-only? init]} settings
            process (repl/start workspace {:operations operations :read-paths @paths :event! (:event! settings)
                                           :read-only? read-only?})]
        (try
          (when (and (not read-only?) init)
            (swap! state assoc :helpers (not-empty (repl/run! process "init" init))))
          (reset! worker process)
          (catch Exception e (.close ^Closeable process) (throw e))))))

(defn add-read! [{:keys [settings worker paths state]} path]
  (let [path (sandbox/read-path (:workspace settings) path)]
    (when-not (some #{path} @paths)
      (swap! paths conj path)
      (stop-worker! worker)
      (swap! state assoc :restarted? true))
    path))

(defn- stopped! [{:keys [state worker event!]}]
  (stop-worker! worker)
  (swap! state assoc :restarted? true)
  (event! {:type :notice :text "REPL restarted. Bindings were cleared; file changes may remain."}))

(defn evaluate!
  ([session code] (evaluate! session code false))
  ([{:keys [denied? event!] :as session} code strict?]
   (vreset! denied? false)
   (event! {:type :status :text "Evaluating"})
   (try
     (let [worker (worker! session)
           value (if strict? (repl/run! worker "eval" code) (repl/evaluate worker code))]
       (when @denied? (throw (ex-info "Host request declined." {:declined true})))
       value)
     (catch InterruptedException e (stopped! session) (throw e))
     (catch clojure.lang.ExceptionInfo e
       (when (:reset-worker (ex-data e)) (stopped! session))
       (throw e)))))

(defn- evaluate-cell [{:keys [event! authorize!] :as session} code title]
  (let [id (str (random-uuid))]
    (event! {:type :cell :code code :title title :id id})
    (try
      (when-not (authorize! {:cell code})
        (throw (ex-info (if (get-in session [:settings :interactive?]) "Cell declined."
                            "Cell requires approval. Use --yes to run sandboxed cells.")
                        {:declined true})))
      (let [result (evaluate! session code)]
        (event! {:type :result :id id :text result})
        result)
      (catch Exception e
        (event! {:type :result :id id :text (or (ex-message e) "Interrupted") :error? true})
        (throw e)))))

(defn- turn! [{:keys [event! state settings operations paths] :as session} prompt]
  (let [{:keys [messages model effort restarted? helpers]} @state
        policy (:policy session)
        params (assoc (select-keys settings [:connection :workspace :read-only? :tool-history-chars :guidance :steer!])
                      :model model :effort effort :operations operations :helpers helpers
                      :read-paths @paths :restarted? restarted?
                      :unattended? (permissions/unattended? policy)
                      :evaluate (partial evaluate-cell session)
                      :on-request #(do (swap! state dissoc :usage)
                                       (event! {:type :status :text "Thinking"}))
                      :observe (fn [event]
                                 (if (= :usage (:type event))
                                   (swap! state update :usage merge (dissoc event :type))
                                   (event! event)))
                      :emit #(event! {:type :delta :text %})
                      :checkpoint! #(checkpoint! session {:messages (subvec % 1) :pending nil}))
        transcript (into (agent/initial-history params) messages)]
    ;; A crash can leave a prompt or a complete tool round, never a half-pair.
    ;; Restoring a session never runs code or submits a prompt automatically.
    (checkpoint! session {:pending prompt :interrupted? true})
    (let [completed (agent/turn params transcript prompt)]
      (checkpoint! session {:messages (subvec completed 1) :interrupted? false :pending nil :restarted? false}))))

(defn prompt!
  ([session prompt] (prompt! session prompt nil))
  ([session prompt ^Duration budget]
   (when (str/blank? prompt) (throw (ex-info "A prompt is required." {})))
   (if-not budget
     (turn! session prompt)
     (let [caller (Thread/currentThread)
           expired? (volatile! false)
           timer (Thread/startVirtualThread
                  (fn []
                    (try (Thread/sleep budget)
                         (vreset! expired? true)
                         (.interrupt caller)
                         (catch InterruptedException _))))]
       (try
         (binding [permissions/*unattended* true]
           (turn! session prompt))
         (catch InterruptedException e
           (if @expired?
             (throw (ex-info "Time limit reached. Work stopped." {:cancelled true} e))
             (throw e)))
         (finally (.interrupt timer)))))))

(defn open-session
  [{:keys [model connection resume save? workspace approve event! agents mcp read-only?
           model-override effort-override] :as settings}]
  (let [settings (assoc settings :workspace (sandbox/workspace workspace))
        guidance (when connection (guidance/discover settings))
        settings (assoc settings :guidance (:instructions guidance))
        paths (atom (mapv #(sandbox/read-path (:workspace settings) %) (:read-paths settings)))
        policy (permissions/policy settings)
        authorize! (partial permissions/authorize! policy approve)
        denied? (volatile! false)
        clients (mcp/open-session mcp)
        worker (atom nil)
        jobs (atom {})
        store (when (or save? resume) (history/open-session settings resume))
        close! (fn []
                 (run! #(future-cancel (:job %)) (vals @jobs))
                 (try (stop-worker! worker)
                      (finally
                        (try (.close ^Closeable clients)
                             (finally (when store (.close ^Closeable store)))))))]
    (try
      (let [snapshot (:snapshot store)
            state (atom (merge {:messages [] :model model :effort (:effort settings)} snapshot
                               {:restarted? (boolean snapshot)}
                               (when model-override {:model model-override})
                               (when effort-override {:effort effort-override})))
            broker (assoc settings :clients clients :paths paths
                          :approve (fn [action]
                                     ;; The prelude defines helpers. It has no host authority.
                                     (when (and @worker (not @denied?))
                                       (if (authorize! action)
                                         (do (event! {:type :host :action action}) true)
                                         (do (vreset! denied? true) false)))))
            operations (cond-> (into (sorted-map) (:operations guidance))
                         (not read-only?) (into (capabilities/operations broker))
                         (and (not read-only?) agents connection)
                         (into (review/operations (assoc broker :guidance-ops (:operations guidance)) jobs)))
            session {:id (or (:id store) (str (random-uuid))) :state state :store store
                     :settings settings :paths paths :policy policy :worker worker :jobs jobs
                     :operations operations :event! event! :authorize! authorize! :denied? denied?
                     :sources (:sources guidance) :skills (:skills guidance)
                     :messages (:messages @state) :close! close!}]
        (when (and connection (str/blank? (:model @state)))
          (throw (ex-info "Choose --model ID or PARENSAIL_MODEL. Use --models to list IDs." {})))
        (when (:init settings) (worker! session))
        (assoc session :prompt! #(prompt! session % (:budget settings))))
      (catch Exception e (close!) (throw e)))))
