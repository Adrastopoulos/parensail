(ns parensail.workbench
  "Session-local sources for the composer. Painting a frame performs no I/O."
  (:require [parensail.config :as config]
            [parensail.project :as project]
            [parensail.provider :as provider]
            [parensail.ribbon :as ribbon])
  (:import [java.util.concurrent ArrayBlockingQueue ThreadPoolExecutor
            ThreadPoolExecutor$DiscardPolicy TimeUnit]))

(defn- workspace-info [workspace refresh!]
  ;; Each job reads the current worktree, not a snapshot of the triggering
  ;; edit. Keep exactly one pending read if edits arrive during an inspection.
  (let [worker (ThreadPoolExecutor. 0 1 1 TimeUnit/SECONDS (ArrayBlockingQueue. 1)
                                    (.factory (Thread/ofVirtual)) (ThreadPoolExecutor$DiscardPolicy.))
        status (atom nil)
        read! (fn []
                (let [before @status after (project/status workspace)]
                  (when (and (not (.isShutdown worker)) (not= before after))
                    (reset! status after)
                    (refresh!))))]
    {:state status :refresh! #(.execute worker read!) :close! #(.shutdownNow worker)}))

(defn- model-info [connection]
  (try
    (let [models (provider/catalog connection)]
      {:ids (mapv :id models) :windows (into {} (map (juxt :id :context-window)) models)})
    (catch clojure.lang.ExceptionInfo e {:error e})))

(defn open [{:keys [connection workspace] :as settings} current refresh!]
  (let [folder (ribbon/path workspace)
        direct? (= :repl (:action settings))
        repository (workspace-info workspace refresh!)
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
             (when-let [{:keys [state store policy]} @current]
               (let [{:keys [model effort usage running-effort previous-input interrupted? projection]} @state]
                 (assoc @(:state repository) :dir folder :model model :effort effort :running-effort running-effort
                        :input (:input usage) :previous-input previous-input :window (capacity model)
                        :omitted (+ (:omitted-rounds projection 0) (:omitted-answers projection 0))
                        :mode (:mode @policy) :direct? direct? :unsaved? (and (not direct?) (not store))
                        :interrupted? interrupted?))))
     :workspace! (:refresh! repository)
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
