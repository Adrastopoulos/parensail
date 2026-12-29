(ns parensail.agent.jobs
  "Session-owned commands and watches. The calling cell checks permission. Only
  the job runs in the background. Completion queues a notification on the
  terminal's ordinary serial lane, never another concurrent model request."
  (:require [clojure.string :as str]
            [parensail.ui.command-line :as command-line]
            [parensail.workspace.host :as host]
            [parensail.security.permissions :as permissions]
            [parensail.workspace.pull :as pull]))

(defn open [] (atom {:generation 0 :entries {}}))

(defn- summary [entry]
  (select-keys entry [:id :label :state :exit :outcome]))

(defn listing [jobs]
  (mapv summary (sort-by :started (vals (:entries @jobs)))))

(defn- entry! [jobs id]
  (or (get-in @jobs [:entries id]) (throw (ex-info "Unknown job. See (job/list)." {}))))

(defn result
  "The latest progress, or one page of the final output. An operator looking at
  the output must not suppress the notification for the agent."
  [jobs id offset collect?]
  (when-not jobs (throw (ex-info "Background jobs are disabled." {})))
  (locking jobs
    (let [{:keys [state progress out pending?] :as entry} (entry! jobs id)
          value (summary entry)]
      (if (= state :running)
        (assoc value :progress @progress)
        (let [out (or out "")
              end (min (count out) (+ 8000 (if (nat-int? offset) offset 0)))]
          (when-not (and (nat-int? offset) (<= offset end))
            (throw (ex-info "Give an offset within the job's output." {})))
          (when (and pending? collect?) (swap! jobs update-in [:entries id] dissoc :pending?))
          (cond-> (assoc value :out (subs out offset end))
            (< end (count out)) (assoc :next end)))))))

(defn ready [jobs]
  (keep (fn [[id entry]] (when (:pending? entry) id)) (:entries @jobs)))

(defn notification!
  "Claim a real completion once. Neither a stale event nor the live image can
  supply prompt text. In particular, output must not authorize a typed URL."
  [jobs id]
  (locking jobs
    (let [{:keys [pending? exit outcome state]} (get-in @jobs [:entries id])]
      (when pending?
        (swap! jobs update-in [:entries id] dissoc :pending?)
        (str "Background notification, not a new instruction: job " id " " (name (or outcome state))
             (when exit (str " (exit " exit ")")) ". Read (job/result " (pr-str id) ") and continue only the requested work.")))))

(defn- finish! [jobs id event! wake? result]
  (when-let [entry (locking jobs
                     (let [entry (get-in @jobs [:entries id])]
                       (when (= :running (:state entry))
                         (let [final (-> entry (dissoc :thread :progress) (merge result) (assoc :pending? wake?))]
                           (swap! jobs assoc-in [:entries id] final)
                           final))))]
    (event! {:type :job-ready :id id :wake? wake?
             :text (str "Job " id " · " (name (or (:outcome entry) (:state entry)))
                        (when-let [exit (:exit entry)] (str " · exit " exit)) " · (jobs \"" id "\")")})))

(defn- run-job [run progress]
  (try
    (let [{:keys [exit outcome] :as result} (run #(vreset! progress %))]
      (assoc result :state (if (or (and exit (not (zero? exit))) (#{:checks-failed :conflict :left-queue} outcome))
                             :failed :finished)))
    (catch InterruptedException _ {:state :stopped})
    (catch Exception e {:state :failed :out (or (ex-message e) "Job failed.")})))

(defn- room [entries]
  ;; Each command has up to 256 KiB of output. Do not retain it forever or
  ;; discard an unread notification to make space.
  (if (< (count entries) 64)
    entries
    (if-let [old (first (sort-by :started (remove #(or (:pending? %) (:thread %)) (vals entries))))]
      (dissoc entries (:id old))
      (throw (ex-info "There are 64 active jobs. Finish or stop one before starting another." {})))))

(defn start!
  "Starts a job. prepare asks for permission on the calling thread, and returns the
  function that runs in the background."
  [{:keys [background event! wake?]} label watch prepare]
  (when permissions/*unattended*
    (throw (ex-info "Background work cannot outlive a timed turn. Run the command directly." {})))
  (let [{:keys [generation entries]} @background]
    (or (when watch (some #(when (and (= watch (:watch %)) (:thread %)) (summary %)) (vals entries)))
        (let [run (prepare)
              id (subs (str (random-uuid)) 0 8)
              progress (volatile! nil)
              wake? (boolean (and wake? (wake?)))
              thread (.unstarted (Thread/ofVirtual)
                                 #(finish! background id event! wake? (run-job run progress)))
              entry {:id id :state :running :label (subs label 0 (min 200 (count label))) :watch watch
                     :started (System/nanoTime) :thread thread :progress progress}]
          ;; Stop can race a permission question. Do not start a process after
          ;; stop, or let it finish before it can be found by its caller.
          (locking background
            (when (or (not= generation (:generation @background)) (:closed? @background) (Thread/interrupted))
              (throw (InterruptedException.)))
            (swap! background update :entries #(assoc (room %) id entry))
            (event! {:type :notice :text (str "Job " id " started · (jobs \"" id "\")")})
            (.start thread))
          (summary entry)))))

(defn- cancel [entry]
  (cond-> (dissoc entry :pending?)
    (:thread entry) (assoc :state :stopped :out @(:progress entry))))

(defn- interrupt! [jobs entries]
  (let [active (filterv :thread entries)]
    (doseq [{:keys [^Thread thread]} active] (.interrupt thread))
    (doseq [{:keys [^Thread thread id]} active]
      (.join thread)
      (swap! jobs update-in [:entries id] dissoc :thread :progress))))

(defn stop! [jobs id]
  (when-not jobs (throw (ex-info "Background jobs are disabled." {})))
  (let [entry (locking jobs
                (let [entry (cancel (entry! jobs id))]
                  (swap! jobs assoc-in [:entries id] entry)
                  entry))]
    (interrupt! jobs [entry])
    (summary entry)))

(defn cancel! [jobs close?]
  (let [after (locking jobs
                (swap! jobs #(-> % (update :generation inc) (update :entries update-vals cancel)
                                 (cond-> close? (assoc :closed? true)))))]
    (interrupt! jobs (vals (:entries after)))))

(defn- start-command! [{:keys [commands approve command-timeout-seconds] :as session} args]
  (let [options (when (map? (last args)) (last args))
        argv (host/argv (if options (butlast args) args))
        dir (host/directory session (get options "dir"))
        outside? (get options "host" false)]
    (when-not (boolean? outside?) (throw (ex-info "Use :host true or false." {})))
    (when (and outside? (not commands)) (throw (ex-info "Host commands are disabled." {})))
    (start! session (command-line/text argv) nil
            (fn []
              (if outside?
                (do (host/approve! approve {:outside-sandbox argv :cwd dir})
                    (fn [progress!] (host/execute (host/command dir argv) {:progress! progress!} command-timeout-seconds)))
                (host/project-task session dir argv))))))

(defn operations [{:keys [background commands workspace approve] :as session}]
  (cond-> {"job/start" {:usage (str "(job/start \"shell line\") or (job/start program arg ...) starts a sandboxed command and returns :id."
                                    " Optional final map {:dir path" (when commands " :host true") "}."
                                    " Finish your turn instead of polling; completion wakes you. Jobs end with the session.")
                        :invoke (fn [& args] (start-command! session args))}
           "job/list" {:usage "(job/list) commands and watches of this session, including the last finished jobs"
                       :invoke #(listing background)}
           "job/result" {:usage "(job/result id [offset]) latest progress or final :out, :exit or :outcome; pass :next as offset for more"
                         :invoke (fn ([id] (result background id 0 true)) ([id offset] (result background id offset true)))}
           "job/stop" {:usage "(job/stop id) stop one command or watch" :invoke (partial stop! background)}}
    commands (assoc "job/watch-pr"
                    {:usage (str "(job/watch-pr \"owner/repo\" number) watches with gh. Returns :id and wakes you on merge, close,"
                                 " a failed required check, queue exit or a conflict after repair. Do not poll.")
                     :invoke (fn [repo number]
                               (let [{:keys [ref] :as target} (pull/target repo number)]
                                 (start! session (str "Watch " ref) (str/lower-case ref)
                                         (fn []
                                           (host/approve! approve {:watch-pr ref :cwd workspace})
                                           (partial pull/watch! workspace target)))))})))
