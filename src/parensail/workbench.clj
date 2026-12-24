(ns parensail.workbench
  "Session-local sources for the composer. Painting a frame performs no I/O."
  (:require [parensail.config :as config]
            [parensail.project :as project]
            [parensail.provider :as provider]
            [parensail.ribbon :as ribbon]
            [parensail.runtime :as runtime])
  (:import [java.util.concurrent ArrayBlockingQueue ThreadPoolExecutor
            ThreadPoolExecutor$DiscardPolicy TimeUnit]))

(defn- workspace-info [initial refresh!]
  ;; Each job reads the current worktree, not a snapshot of the triggering
  ;; edit. Keep exactly one pending read if edits arrive during an inspection.
  (let [worker (ThreadPoolExecutor. 0 1 1 TimeUnit/SECONDS (ArrayBlockingQueue. 1)
                                    (.factory (Thread/ofVirtual)) (ThreadPoolExecutor$DiscardPolicy.))
        status (atom {:workspace initial :dir (ribbon/path initial)})
        read! (fn []
                (try
                  (let [{:keys [workspace] :as before} @status
                        after (merge (select-keys before [:workspace :dir]) (project/status workspace))]
                    (when (and (not (.isShutdown worker)) (not= before after)
                               (compare-and-set! status before after))
                      (refresh!)))
                  (catch InterruptedException _ (.interrupt (Thread/currentThread)))))]
    {:state status
     :refresh! (fn [dir]
                 (when-not (= dir (:workspace @status))
                   (reset! status {:workspace dir :dir (ribbon/path dir)}))
                 (.execute worker read!))
     ;; shutdownNow only requests cancellation. Join the process and pipe readers
     ;; before the launcher shuts down Clojure's future executor.
     :close! #(do (.shutdownNow worker) (.close worker))}))

(defn- model-info [connection]
  (try
    (let [models (provider/catalog connection)]
      {:ids (mapv :id models) :windows (into {} (map (juxt :id :context-window)) models)})
    (catch clojure.lang.ExceptionInfo e {:error e})))

(defn open [{:keys [connection workspace] :as settings} current refresh!]
  (let [direct? (= :repl (:action settings))
        repository (workspace-info workspace refresh!)
        build (runtime/info)
        closed? (atom false)
        entries (atom nil)
        flight (atom nil)
        ;; A passive lookup is tried once. An explicit /models can recover
        ;; from a transient failure, without a retry on every key or redraw.
        load! (fn [explicit?]
                (locking flight
                  (when (and (not @closed?)
                             (or (not @flight) (and explicit? (:error @entries))))
                    (reset! entries nil)
                    (reset! flight
                            (future (reset! entries (model-info connection))
                                    (when-not @closed? (refresh!)))))
                  @flight))
        capacity #(or (config/context-window settings %) (get-in @entries [:windows %]))]
    {:view (fn []
             (when-let [{:keys [id state store policy settings]} @current]
               (let [{:keys [model effort usage running-effort previous-input interrupted? projection]} @state]
                 (assoc @(:state repository) :scratch? (boolean (:scratch-origin settings))
                        :session (when (and id store) (subs id 0 8)) :build build
                        :model model :effort effort :running-effort running-effort
                        :input (:input usage) :previous-input previous-input :window (capacity model)
                        :omitted (+ (:omitted-rounds projection 0) (:omitted-answers projection 0))
                        :mode (:mode @policy) :direct? direct? :unsaved? (and (not direct?) (not store))
                        :interrupted? (and interrupted? (not running-effort))))))
     :workspace! #((:refresh! repository) (or (get-in @current [:settings :workspace]) workspace))
     :window capacity
     :discover! (fn []
                  (when (and connection (not @closed?) (not (capacity (:model @(:state @current)))))
                    (load! false)))
     :models (fn [] (load! false) (:ids @entries))
     :list! (fn []
              (when-let [job (load! true)] @job)
              (when-let [e (:error @entries)] (throw e))
              (:ids @entries))
     :close! (fn []
               (reset! closed? true)
               ((:close! repository))
               (locking flight (when-let [job @flight] (future-cancel job))))}))
