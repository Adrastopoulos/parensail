(ns parensail.review
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.host :as host]
            [parensail.repl.host :as repl])
  (:import [java.util.concurrent ExecutionException]))

(defn- review [{:keys [connection workspace guidance guidance-ops]} model task]
  (with-open [worker (repl/start workspace {:read-only? true :operations guidance-ops})]
    (let [session {:connection connection :workspace workspace :model model
                   :guidance guidance :operations guidance-ops
                   :read-only? true :turn-limit 12 :emit (constantly nil)
                   :evaluate (fn [code _] (repl/evaluate worker code))}]
      (:content (peek (agent/turn session (agent/initial-history session) task))))))

(defn operations [{:keys [workspace approve event!] :as settings} jobs]
  {"agent/spawn"
   {:usage "(agent/spawn {:model \"model-id\" :task \"review ...\"}) starts a read-only reviewer; returns its id"
    :invoke (fn [{:strs [model task]}]
              (when-not (every? #(and (string? %) (not (str/blank? %))) [model task])
                (throw (ex-info "Supply a model ID and task string." {})))
              (when (>= (count @jobs) 4)
                (throw (ex-info "Await a reviewer before starting another (limit 4)." {})))
              (host/approve! approve {:read-only-review task :model model :workspace workspace})
              (let [id (str (random-uuid))]
                (swap! jobs assoc id {:model model :task task
                                      :job (future (review settings model task))})
                (event! {:type :status :text (str "Reviewer started: " model)})
                id))}
   "agent/await"
   {:usage "(agent/await id) returns the review and releases the job"
    :invoke (fn [id]
              (if-let [{:keys [job model]} (get @jobs id)]
                (try (event! {:type :status :text (str "Waiting for " model)})
                     @job
                     (catch InterruptedException e
                       (future-cancel job)
                       (throw e))
                     (catch ExecutionException e
                       (throw (ex-info "Review failed." {} e)))
                     (finally (swap! jobs dissoc id)))
                (throw (ex-info "Unknown or already collected review." {}))))}})
