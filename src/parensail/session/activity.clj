(ns parensail.session.activity
  "Time spent serving prompts, not the lifetime of a process. A tool can pause
  for consent. Charge that interval once, to the person it is waiting for.")

(def ^:private counters {:provider :requests :tool :cells :approval :approvals})
(def ^:private fields
  (concat (keys counters) (vals counters) [:reports :input :output :cache-read :cache-write :cache-write-long :cost :priced]))

(defn totals [activity]
  (into {} (for [k fields, :let [n (get activity k)] :when (nat-int? n)] [k n])))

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

(defn add!
  "Counts a request that ran beside the work of the session. Nobody waited for it."
  [meter usage]
  (swap! meter (partial merge-with +) (assoc usage :requests 1 :reports 1)))

(defn- switch [activity phase now]
  (cond-> (settle activity now) phase (assoc :phase phase :since now)))

(defn during
  "Instrument one operation in the session's serial work lane. Keep monotonic
  timestamps in memory only; durations are nanoseconds."
  [meter phase f]
  (if-not meter
    (f)
    (let [[before] (swap-vals! meter #(-> % (switch phase (System/nanoTime))
                                          (update (counters phase) (fnil inc 0))))]
      (try (f)
           (finally (swap! meter switch (:phase before) (System/nanoTime)))))))
