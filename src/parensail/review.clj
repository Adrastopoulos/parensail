(ns parensail.review
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.host :as host]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl])
  (:import [java.util.concurrent CancellationException ExecutionException]))

(defn- review [{:keys [connection workspace guidance inspection-ops]} model task]
  (with-open [worker (repl/start workspace {:read-only? true :operations inspection-ops})]
    (let [session {:connection connection :workspace workspace :model model
                   :guidance guidance :operations inspection-ops
                   :read-only? true :turn-limit 12
                   :complete (provider/completer {:connection connection :model model :emit (constantly nil)})
                   :evaluate (fn [code _] (repl/evaluate worker code))}]
      ;; This loop runs in the core as released, so a live change to the
      ;; author's loop cannot influence its reviewer.
      (:content (peek (agent/run session [] task))))))

(defn- cancel-job! [jobs id job]
  ;; Completion may win the race with cancel. Leave that report for await.
  (future-cancel job)
  (when (future-cancelled? job)
    (swap! jobs dissoc id)))

(defn cancel!
  "Signal this session's outstanding reviews and invalidate pending approvals.
  Finished reports remain collectable. New spawns use the next generation."
  [jobs]
  ;; Metadata keeps generation changes atomic with registration, without
  ;; adding a synthetic entry to /jobs or counting it against the limit.
  (let [[before _] (swap-vals! jobs vary-meta assoc ::generation (Object.))]
    (doseq [[id {:keys [job]}] before]
      (cancel-job! jobs id job))))

(defn- check-capacity [entries]
  (when (>= (count entries) 4)
    (throw (ex-info "Await a reviewer before starting another (limit 4)." {}))))

(defn- register! [jobs generation settings model task]
  ;; The future must be visible to cancel! before it can open a worker.
  (let [id (str (random-uuid))
        ready (promise)
        job (future (when @ready (review settings model task)))]
    (try
      (swap! jobs (fn [entries]
                    (when-not (identical? generation (::generation (meta entries)))
                      (throw (ex-info "Review cancelled." {:cancelled true})))
                    (check-capacity entries)
                    (assoc entries id {:model model :task task :job job})))
      (deliver ready true)
      id
      (finally (deliver ready false)))))

(defn operations [{:keys [workspace approve event!] :as settings} jobs]
  {"agent/spawn"
   {:usage "(agent/spawn {:model \"model-id\" :task \"review ...\"}) starts a read-only reviewer; returns its id"
    :invoke (fn [{:strs [model task]}]
              (when-not (every? #(and (string? %) (not (str/blank? %))) [model task])
                (throw (ex-info "Supply a model ID and task string." {})))
              (let [entries @jobs
                    generation (::generation (meta entries))]
                (check-capacity entries)
                (host/approve! approve {:read-only-review task :model model :workspace workspace})
                (let [id (register! jobs generation settings model task)]
                  (event! {:type :status :text (str "Reviewer started: " model)})
                  id)))}
   "agent/await"
   {:usage "(agent/await id) returns the review and releases the job"
    :invoke (fn [id]
              (if-let [{:keys [job model]} (get @jobs id)]
                (try
                  (event! {:type :status :text (str "Waiting for " model)})
                  (let [report @job]
                    (swap! jobs dissoc id)
                    report)
                  (catch InterruptedException e
                    (cancel-job! jobs id job)
                    (throw e))
                  (catch CancellationException _
                    (swap! jobs dissoc id)
                    (throw (ex-info "Review cancelled." {:cancelled true})))
                  (catch ExecutionException e
                    (swap! jobs dissoc id)
                    (throw (ex-info "Review failed." {} e))))
                (throw (ex-info "Unknown or already collected review." {}))))}})
