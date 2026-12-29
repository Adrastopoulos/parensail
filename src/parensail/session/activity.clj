(ns parensail.session.activity
  "Time spent serving prompts, not the lifetime of a process. A tool can pause
  for consent. Charge that interval once, to the person it is waiting for.")

(def ^:private counters {:provider :requests :tool :cells :approval :approvals})
(def ^:private fields
  (concat (keys counters) (vals counters) [:reports :input :output :cache-read :cache-write :cache-write-long :cost :priced]))

(defn totals [{:keys [helpers] :as activity}]
  (cond-> (into {} (for [k fields, :let [n (get activity k)] :when (nat-int? n)] [k n]))
    (map? helpers) (assoc :helpers (totals helpers))))

(defn- settle [{:keys [since phase usage] :as activity} now]
  ;; Streaming counters are cumulative snapshots within one request, not
  ;; increments. Only its last report contributes when the phase ends.
  (cond-> activity
    phase (update phase (fnil + 0) (- now since))
    phase (dissoc :phase :since :usage)
    usage (update :reports (fnil inc 0))
    usage (as-> a (merge-with + a usage))))

(defn snapshot [meter]
  (totals (settle @meter (System/nanoTime))))

(defn beside
  "A :complete function for requests that run beside the work of the session, so their
  time does not count. complete-with makes it from an :observe function. path tells
  where in the meter their tokens go: [:helpers] for the agents that helped."
  [meter path complete-with]
  (let [usage (volatile! nil)
        complete (complete-with #(when (= :usage (:type %)) (vreset! usage (dissoc % :type))))
        add (fn [totals] (merge-with + totals (assoc @usage :requests 1 :reports 1)))]
    (fn [tool messages]
      (vreset! usage nil)
      (try (complete tool messages)
           (finally (when (and meter @usage)
                      (swap! meter #(if (seq path) (update-in % path add) (add %)))))))))

(defn- switch
  "Applies f to the operations that run, of which the last one gets the time."
  [activity f now]
  (let [activity (update (settle activity now) :running f)
        phase (peek (:running activity))]
    (cond-> activity phase (assoc :phase phase :since now))))

(defn- without
  "Operations can overlap, so the one that ends need not be the last."
  [phase running]
  (let [at (.lastIndexOf ^java.util.List running phase)]
    (into (subvec running 0 at) (subvec running (inc at)))))

(defn during
  "Instrument one operation in the session's serial work lane. Keep monotonic
  timestamps in memory only; durations are nanoseconds."
  [meter phase f]
  (if-not meter
    (f)
    (do (swap! meter #(-> % (switch (fn [running] (conj (or running []) phase)) (System/nanoTime))
                          (update (counters phase) (fnil inc 0))))
        (try (f)
             (finally (swap! meter switch (partial without phase) (System/nanoTime)))))))
