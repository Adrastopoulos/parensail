(ns parensail.ui.workbench
  "What the status line shows. Painting a frame performs no I/O."
  (:require [parensail.config :as config]
            [parensail.ui.ribbon :as ribbon])
  (:import [java.util.concurrent ArrayBlockingQueue CompletableFuture Executor ThreadPoolExecutor
            ThreadPoolExecutor$DiscardPolicy TimeUnit]))

(defn- workspace-info [initial read-status refresh!]
  ;; Each job reads the current worktree, not a snapshot of the triggering
  ;; edit. Keep exactly one pending read if edits arrive during an inspection.
  (let [worker (ThreadPoolExecutor. 0 1 1 TimeUnit/SECONDS (ArrayBlockingQueue. 1)
                                    (.factory (Thread/ofVirtual)) (ThreadPoolExecutor$DiscardPolicy.))
        status (atom {:workspace initial :dir (ribbon/path initial)})
        read! (fn []
                (try
                  (let [{:keys [workspace] :as before} @status
                        after (merge (select-keys before [:workspace :dir]) (read-status workspace))]
                    (when (and (not (.isShutdown worker)) (not= before after)
                               (compare-and-set! status before after))
                      (refresh!)))
                  (catch clojure.lang.ExceptionInfo _)
                  (catch InterruptedException _ (.interrupt (Thread/currentThread)))))]
    {:state status
     :refresh! (fn [dir]
                 (when-not (= dir (:workspace @status))
                   (reset! status {:workspace dir :dir (ribbon/path dir)}))
                 (.execute worker read!))
     ;; shutdownNow only requests cancellation. Join the running read.
     :close! #(do (.shutdownNow worker) (.close worker))}))

(defn- model-info [catalog]
  (try
    (let [models (catalog)]
      {:ids (mapv :id models) :windows (into {} (map (juxt :id :context-window)) models)
       :efforts (into {} (map (juxt :id :efforts)) models)})
    (catch clojure.lang.ExceptionInfo e {:error e})))

(defn open
  "session is an atom with the open session. status reads the Git state of a
  directory, and catalog lists the models."
  [{:keys [session direct? refresh! status catalog]}]
  (let [workspace #(get-in @session [:settings :workspace])
        repository (workspace-info (workspace) status refresh!)
        closed? (atom false)
        models (atom nil)
        known #(some-> ^CompletableFuture @models (.getNow nil))
        ;; A passive lookup is tried once. An explicit (models) can recover
        ;; from a transient failure, without a retry on every key or redraw.
        load! (fn [explicit?]
                (locking models
                  (when (and (not @closed?) (or (nil? @models) (and explicit? (:error (known)))))
                    (let [lookup (CompletableFuture/supplyAsync #(model-info catalog) (reify Executor (execute [_ task] (Thread/startVirtualThread task))))]
                      (reset! models lookup)
                      (.thenRun lookup #(when (and (not @closed?) (identical? lookup @models)) (refresh!)))))
                  @models))
        capacity #(or (config/context-window (:settings @session) %) (get-in (known) [:windows %]) (get-in @session [:windows %]))]
    {:view (fn []
             (when-let [{:keys [state store policy settings]} @session]
               (let [{:keys [model effort usage running-effort previous-input interrupted?]} @state]
                 (assoc @(:state repository) :scratch? (boolean (:scratch-origin settings))
                        :model model :effort effort :running-effort running-effort
                        :input (:input usage) :previous-input previous-input :window (capacity model)
                        :running (:running @session) :goal (:goal @session)
                        :mode (:mode @policy) :direct? direct? :unsaved? (and (not direct?) (not store))
                        :interrupted? (and interrupted? (not running-effort))))))
     :workspace! #((:refresh! repository) (workspace))
     :window capacity
     :discover! (fn []
                  (when (and (not direct?) (not @closed?) (not (capacity (:model @(:state @session)))))
                    (load! false)))
     :models (fn [] (load! false) (:ids (known)))
     :efforts (fn [model] (load! false) (get-in (known) [:efforts model]))
     :list! (fn []
              (let [{:keys [ids error]} (some-> ^CompletableFuture (load! true) .get)]
                (when error (throw error))
                ids))
     ;; Another service has other models.
     :forget! #(reset! models nil)
     :close! (fn []
               (reset! closed? true)
               ((:close! repository)))}))
