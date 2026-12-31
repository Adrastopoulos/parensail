(ns parensail.session.activity
  "Time spent serving prompts, not the lifetime of a process. A tool can pause
  for consent. Charge that interval once, to the person it is waiting for.")

(def ^:private counters {:provider :requests :tool :cells :approval :approvals})
(def ^:private fields
  (concat (keys counters) (vals counters) [:reports :input :output :cache-read :cache-write :cache-write-long :cost :priced]))

(defn totals [{:keys [helpers] :as activity}]
  (cond-> (into {} (for [k fields, :let [n (get activity k)] :when (nat-int? n)] [k n]))
    (map? helpers) (assoc :helpers (totals helpers))))

(defn- settle [{:keys [since phase] :as activity} now]
  (cond-> activity
    phase (update phase (fnil + 0) (- now since))
    phase (dissoc :phase :since)))

(defn- report
  "Adds what a request reported. Streaming counters are cumulative snapshots within
  one request, not increments, so only the last one counts, when the request ends.
  Another operation can start or end before that."
  [{:keys [usage] :as activity}]
  (cond-> (dissoc activity :usage)
    usage (-> (update :reports (fnil inc 0)) (as-> a (merge-with + a usage)))))

(defn snapshot [meter]
  (totals (report (settle @meter (System/nanoTime)))))

(defn cost
  "What the requests of the chat and its helpers cost together, or nil if the cost of
  one is unknown. A request that still runs is not unknown before it ends."
  [meter]
  (let [{:keys [running usage] :as activity} @meter
        waiting (if (and (some #{:provider} running) (nil? usage)) 1 0)
        {:keys [helpers] :as own} (totals (report activity))
        unknown (fn [{:keys [requests priced] :or {requests 0 priced 0}}] (- requests priced))]
    (when (and (= waiting (unknown own)) (zero? (unknown helpers)))
      (when-let [costs (seq (keep :cost [own helpers]))] (reduce + costs)))))

(defn beside
  "A :complete function for requests that run beside the work of the session, so their
  time does not count. complete-with makes it from an :observe function. path tells
  where in the meter they go: [:helpers] for the agents that helped. A request that
  fails or reports no usage counts too, because it can have a cost."
  [meter path complete-with]
  (let [usage (volatile! nil)
        complete (complete-with #(when (= :usage (:type %)) (vreset! usage (dissoc % :type))))
        add (fn [totals] (merge-with + totals {:requests 1} (when-let [used @usage] (assoc used :reports 1))))]
    (fn [tool messages]
      (vreset! usage nil)
      (try (complete tool messages)
           (finally (when meter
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
             (finally (swap! meter #(cond-> (switch % (partial without phase) (System/nanoTime))
                                      (= :provider phase) report)))))))
