(ns parensail.agent.jobs
  "Everything that runs beside the turns of a session, in one table: cells that
  take long, commands, watches and agents. It goes on until it ends or somebody
  stops it by its ID. The model hears of an end, or of another notice, once: at
  the next tool boundary of a turn that runs, or else in a turn that it wakes."
  (:require [clojure.string :as str]
            [parensail.ui.command-line :as command-line]
            [parensail.workspace.host :as host]
            [parensail.workspace.output :as output]
            [parensail.security.permissions :as permissions]
            [parensail.security.policy :as policy]
            [parensail.workspace.pull :as pull]))

(def ^:private entry-limit 64)
(def ^:private page-size 8000)
(def ^:private log-news "What the model gets of a log without asking, in bytes." 4000)
(def ^:private report-news "The same of a text that was written for it." 16000)

(defn open [event!] (atom {:generation 0 :entries {} :notes (array-map) :event! event!}))

(defn connect!
  "Sends the events of a table to the session that has it now."
  [jobs event!]
  (swap! jobs assoc :event! event!))

(defn new-id [] (subs (str (random-uuid)) 0 8))

;; Waiting. The monitor of the table tells of every change that can matter.

(defn signal!
  "Lets everyone who waits look again."
  [jobs]
  (locking jobs (.notifyAll ^Object jobs)))

(defn- wait-for!
  "Waits until ready? is true. remaining gives the milliseconds left, or nil for
  no limit. Returns whether it became ready."
  [jobs ready? remaining]
  (locking jobs
    (loop []
      (let [ms (remaining)]
        (cond (ready?) true
              (nil? ms) (do (.wait ^Object jobs) (recur))
              (pos? ms) (do (.wait ^Object jobs (long ms)) (recur))
              :else false)))))

(defn press!
  "Tells whether a message of the person waits for the turn that runs. Then
  nothing keeps the turn waiting."
  [jobs on?]
  (swap! jobs assoc :pressing? (boolean on?))
  (signal! jobs))

(defn pressing? [jobs] (:pressing? @jobs))

(defn- timer [ms]
  (let [end (+ (System/nanoTime) (* 1000000 (long ms)))]
    #(long (Math/ceil (/ (- end (System/nanoTime)) 1e6)))))

(defn- summary [{:keys [kind] :as entry}]
  (cond-> (select-keys entry [:id :label :state :exit :outcome]) kind (assoc :kind kind)))

(defn listing [jobs]
  (mapv summary (sort-by :started (vals (:entries @jobs)))))

(defn running
  "How many entries have not ended."
  [jobs]
  (count (filter #(= :running (:state %)) (vals (:entries @jobs)))))

(defn fleeting
  "How many of these end with this process. A watch starts again in the next one."
  [jobs]
  (count (filter #(and (= :running (:state %)) (not (:again %))) (vals (:entries @jobs)))))

(defn- entry! [jobs id]
  (or (get-in @jobs [:entries id]) (throw (ex-info "Unknown job. See (job/list)." {}))))

(defn- progress-text [{:keys [progress]}]
  (cond (fn? progress) (progress) (instance? clojure.lang.IDeref progress) @progress :else progress))

(defn result
  "The state of a job with the start and the end of its output, or one page of it.
  An operator looking at the output must not suppress the notification for the agent."
  [jobs id offset collect?]
  (when-not (or (nil? offset) (nat-int? offset)) (throw (ex-info "Give an offset within the output, from 0." {:argument true})))
  (locking jobs
    (let [{:keys [state output errors pending?] :as entry} (entry! jobs id)
          value (merge (summary entry)
                       (when output (if offset (output/page output offset page-size) {:out (output/excerpt output page-size)})))]
      (if (= state :running)
        (if-let [progress (progress-text entry)] (assoc value :progress progress) value)
        (do (when (and pending? collect?) (swap! jobs update-in [:entries id] dissoc :pending?))
            (cond-> value (not (str/blank? errors)) (assoc :err errors)))))))

;; News for the model

(defn news? [jobs]
  (let [{:keys [notes entries]} @jobs]
    (boolean (or (seq notes) (some :pending? (vals entries))))))

(defn told?
  "Whether a job has ended and the model has heard of it. One that the table no
  longer has is old."
  [jobs id]
  (let [{:keys [state pending?]} (get-in @jobs [:entries id])]
    (and (not= :running state) (not pending?))))

(defn heard!
  "The model has the end of a job from elsewhere, so it is no news."
  [jobs id]
  (swap! jobs update :entries #(if (% id) (update % id dissoc :pending?) %))
  nil)

(defn closed?
  "Whether the session of this table has ended."
  [jobs]
  (boolean (:closed? @jobs)))

(defn ready
  "The IDs of the news that nobody has told the model."
  [jobs]
  (let [{:keys [notes entries]} @jobs]
    (into (vec (keys notes)) (keep (fn [[id entry]] (when (:pending? entry) id))) entries)))

(defn- tell-event! [jobs id text]
  (when-let [event! (:event! @jobs)] (event! {:type :job-ready :id id :wake? true :text text})))

(defn note!
  "One notice for the model, which code of the core made. It waits for the next
  result or prompt. The same id again replaces a notice that the model has not got."
  [jobs {:keys [id text]}]
  (locking jobs (swap! jobs update :notes assoc id text) (signal! jobs)))

(defn tell!
  "The same, and wakes the chat if it rests."
  [jobs {:keys [id] :as notice}]
  (note! jobs notice)
  (tell-event! jobs id nil))

(defn untell! [jobs id]
  (swap! jobs update :notes dissoc id)
  nil)

(defn- seconds [{:keys [started ended]}]
  (when (and started ended) (str " after " (quot (- ended started) 1000000000) " s")))

(defn- headline [{:keys [id kind label state outcome exit] :as entry}]
  (str (str/capitalize (name (or kind :job))) " " id " (" label ") " (name (or outcome state))
       (when exit (str ", exit " exit)) (seconds entry)))

(defn report
  "What the model hears of an entry that ended."
  [{:keys [output report? errors] :as entry}]
  (let [text (when output (output/excerpt output (if report? report-news log-news)))]
    (str (headline entry) "."
         (when-not (str/blank? text) (str "\n" text))
         ;; A log has the errors already.
         (when (and errors (str/blank? text)) (str "\n" errors)))))

(defn- with-text
  "Keeps a text that a job returned like the log of a command."
  [{:keys [out] :as result} id]
  (cond-> (dissoc result :out)
    out (assoc :report? true :output (doto (output/open id) (output/append-text! out)))))

(defn news!
  "Takes everything that the model has not heard, as text, or nil. The caller
  gives it to the model beside a prompt or a result, never as words of the person."
  [jobs]
  (locking jobs
    (let [[{:keys [notes entries]}] (swap-vals! jobs #(-> % (assoc :notes (array-map))
                                                          (update :entries update-vals (fn [entry] (dissoc entry :pending?)))))
          ended (sort-by :ended (filter :pending? (vals entries)))]
      (not-empty (str/join "\n\n" (concat (map report ended) (vals notes)))))))

;; Entries

(defn- room [entries]
  ;; Do not retain output forever or discard an unread notification to make space.
  (if (< (count entries) entry-limit)
    entries
    (if-let [old (first (sort-by :started (remove #(or (:pending? %) (= :running (:state %))) (vals entries))))]
      (dissoc entries (:id old))
      entries)))

(defn add!
  "Registers something that runs. :kind is :cell, :command, :watch or :agent.
  :stop! ends it and waits for that. :progress is text, or a function for it.
  :output is an output, if it prints. With another :state it is only kept to be read."
  [jobs {:keys [id label] :as entry}]
  (let [entry (merge {:id (or id (new-id)) :state :running :started (System/nanoTime)} entry
                     {:label (subs label 0 (min 200 (count label)))})]
    (swap! jobs update :entries #(assoc (room %) (:id entry) entry))
    entry))

(defn end!
  "Ends an entry once, with :state :finished, :failed or :stopped and what else
  there is: :exit, :outcome, :out or :errors. The model hears of it unless quiet?."
  ([jobs id result] (end! jobs id result false))
  ([jobs id result quiet?]
   (when-let [entry (locking jobs
                      (let [entry (get-in @jobs [:entries id])]
                        (when (= :running (:state entry))
                          (let [final (-> entry (dissoc :progress :stop!) (merge (with-text result id))
                                          (assoc :pending? (not quiet?) :ended (System/nanoTime)))]
                            (swap! jobs assoc-in [:entries id] final)
                            (signal! jobs)
                            final))))]
     (when-let [event! (:event! @jobs)]
       (event! {:type :job-ready :id id :wake? (not quiet?)
                :text (str (headline entry) " · (jobs \"" id "\")")}))
     entry)))

(defn wait!
  "Waits until one of ids has ended or has a notice, and returns those that have.
  Returns [] after ms, or at once when the person has a message for the turn."
  [jobs ids ms]
  (let [found (fn [] (let [{:keys [entries notes]} @jobs]
                       (filterv #(or (contains? notes %) (not= :running (get-in entries [% :state]))) ids)))]
    (wait-for! jobs #(or (pressing? jobs) (seq (found))) (timer ms))
    (found)))

;; Cells

(defn run-cell!
  "Runs work on a thread of its own and waits for it: at most ms milliseconds, or
  to its end without ms, and never while the person has a message for the turn. ms
  does not count the time that paused gives, in milliseconds or nil while the
  person is asked. Returns {:value v}, {:error e}, or nil when it goes on, then as
  an entry that ends with (ending outcome). An interrupt of the caller stops the work."
  [jobs {:keys [ms paused away! ending] :as entry} work]
  (let [outcome (atom nil)
        thread (.unstarted (Thread/ofVirtual)
                           (bound-fn []
                             (reset! outcome (try {:value (work)} (catch Throwable e {:error e})))
                             (signal! jobs)))
        stop! (fn [] (.interrupt thread) (.join thread))
        left (when ms (timer ms))
        remaining (fn [] (when left (when-let [held (paused)] (+ (left) held))))]
    (.start thread)
    (try
      (wait-for! jobs #(or @outcome (pressing? jobs)) remaining)
      (catch InterruptedException e (stop!) (throw e)))
    (or @outcome
        (let [id (:id (add! jobs (-> entry (dissoc :ms :paused :away! :ending) (assoc :stop! stop!))))]
          (away!)
          (Thread/startVirtualThread (fn [] (.join thread) (end! jobs id (ending @outcome))))
          nil))))

;; Commands and watches

(defn- run-job [run]
  (try
    (let [{:keys [exit outcome out err]} (run)]
      (cond-> {:state (if (or (and exit (not (zero? exit))) (and outcome (not= :merged outcome))) :failed :finished)}
        exit (assoc :exit exit) outcome (assoc :outcome outcome) out (assoc :out out) (not (str/blank? err)) (assoc :errors err)))
    (catch InterruptedException _ {:state :stopped})
    (catch Exception e {:state :failed :errors (or (ex-message e) "Job failed.")})))

(defn start!
  "Starts a job. prepare asks for permission on the calling thread, and returns the
  function that runs in the background, with a function that takes progress."
  [{:keys [background event! wake?]} {:keys [kind label watch quiet?] :as entry} prepare]
  (when permissions/*unattended*
    (throw (ex-info "Background work cannot outlive a timed turn. Run the command directly." {})))
  (let [{:keys [generation entries]} @background]
    (or (when watch (some #(when (and (= watch (:watch %)) (= :running (:state %))) (summary %)) (vals entries)))
        (do
          (when (<= entry-limit (count (filter #(= :running (:state %)) (vals entries))))
            (throw (ex-info (str "There are " entry-limit " active jobs. Finish or stop one before starting another.") {})))
          (let [run (prepare)
                id (or (:id entry) (new-id))
                progress (volatile! nil)
                quiet? (if (some? quiet?) quiet? (not (and wake? (wake?))))
                thread (.unstarted (Thread/ofVirtual) #(end! background id (run-job (fn [] (run (fn [text] (vreset! progress text))))) quiet?))
                entry (assoc entry :id id :kind (or kind :command) :label label :quiet? quiet? :progress progress :stop! #(do (.interrupt thread) (.join thread)))]
            ;; Stop can race a permission question. Do not start a process after
            ;; stop, or let it finish before it can be found by its caller.
            (locking background
              (when (or (not= generation (:generation @background)) (:closed? @background) (Thread/interrupted))
                (throw (InterruptedException.)))
              (let [entry (add! background entry)]
                (event! {:type :notice :text (str "Job " id " started · (jobs \"" id "\")")})
                (.start thread)
                (summary entry))))))))

(defn- end-all!
  "Stops running entries. The one who asks for that knows it, so it is no news."
  [jobs entries]
  (let [ended (System/nanoTime)
        quiet #(-> % (cond-> (= :running (:state %)) (assoc :state :stopped :ended ended)) (dissoc :pending? :progress :stop!))]
    (swap! jobs update :entries #(reduce (fn [found {:keys [id]}] (update found id quiet)) % entries))
    (signal! jobs)
    ;; Each can take a moment to end.
    (run! deref (mapv (fn [{:keys [stop!]}] (future (when stop! (stop!)))) entries))))

(defn stop! [jobs id]
  (end-all! jobs [(entry! jobs id)])
  (summary (entry! jobs id)))

(defn cancel!
  "Stops everything in the table. Nothing that waits for a permission can start later."
  [jobs close?]
  (let [state (locking jobs
                (swap! jobs #(cond-> (assoc (update % :generation inc) :notes (array-map)) close? (assoc :closed? true))))]
    (end-all! jobs (vals (:entries state)))))

(defn- start-command! [{:keys [commands approve command-timeout-seconds] :as session} args]
  (let [options (when (map? (last args)) (last args))
        argv (host/argv (if options (butlast args) args))
        dir (host/directory session (get options "dir"))
        outside? (get options "host" false)
        id (new-id)
        log (output/open id)]
    (when-not (boolean? outside?) (throw (ex-info "Use :host true or false." {:argument true})))
    (when (and outside? (not commands)) (throw (ex-info "Host commands are disabled." {})))
    (start! session {:id id :kind :command :label (command-line/text argv) :output log}
            (fn []
              (let [run (if outside?
                          (do (host/approve! approve {:outside-sandbox argv :cwd dir})
                              (fn [_] (host/execute (host/command dir argv) {:log log} command-timeout-seconds)))
                          (host/project-task (assoc session :log log) dir argv))]
                ;; The log has both streams in their order.
                (fn [progress!] (select-keys (run progress!) [:exit :err])))))))

(defn- start-watch!
  "again is plain data, from which a later process can start the same watch."
  [{:keys [background workspace] :as session} {:keys [id] :as entry} {:keys [repo number since] :as again} permit!]
  (let [{:keys [ref] :as target} (pull/target repo number)
        id (or id (new-id))
        warn! (fn [text] (when-not (get-in @background [:entries id :quiet?]) (tell! background {:id id :text text})))]
    (start! session (assoc entry :id id :kind :watch :label (str "Watch " ref) :watch (str/lower-case ref) :again again)
            (fn []
              (permit! ref)
              (fn [progress!] (pull/watch! workspace (assoc target :since since :seen? (some? (:id entry))) {:progress! progress! :warn! warn!}))))))

(defn watch-again!
  "Takes up a watch of an earlier process of this chat. Returns whether that is
  allowed here. The person agreed to it then, and it only reads."
  [{:keys [commands command-policy workspace wakes?] :as session} id {:keys [again quiet?]}]
  (try
    (when (and wakes? commands)
      (start-watch! session {:id id :quiet? (boolean quiet?)} again
                    (fn [_] (policy/command! command-policy workspace ["gh" "api" "graphql"])))
      true)
    (catch clojure.lang.ExceptionInfo _ false)))

(defn- result-operation [background]
  {"job/result" {:example "(job/result \"1a2b3c4d\")" :usage (str "(job/result id) state, :exit, start and end of :out, and what went to :err."
                                                                  " (job/result id offset) a page of :out from there; pass :next for more")
                 :invoke (fn ([id] (result background id nil true)) ([id offset] (result background id offset true)))}})

(defn operations
  "wakes? tells whether the session can start a turn by itself. Without that,
  nothing may go on after a turn, and only cut output is in the table."
  [{:keys [background commands workspace approve wakes?] :as session}]
  (cond-> (result-operation background)
    wakes? (assoc "job/start" {:usage (str "(job/start \"shell line\") or (job/start program arg ...) starts a sandboxed command and returns :id."
                                           " Optional final map {:dir path" (when commands " :host true") "}."
                                           " Its end is told to you. Jobs end with the session.")
                               :invoke (fn [& args] (start-command! session args))}
                  "job/list" {:usage "(job/list) long cells, commands, watches and agents of this session, also the last that ended"
                              :invoke #(listing background)}
                  "job/stop" {:usage "(job/stop id) stop one of them" :invoke (partial stop! background)})
    (and wakes? commands)
    (assoc "job/watch-pr"
           {:usage (str "(job/watch-pr \"owner/repo\" number) watches with gh. Returns :id and wakes you on merge, close,"
                        " a failed required check, queue exit or a conflict after repair. Do not poll. It goes on after a crash or restart.")
            :invoke (fn [repo number]
                      (start-watch! session nil {:repo repo :number number :since (System/currentTimeMillis)}
                                    #(host/approve! approve {:watch-pr % :cwd workspace})))})))
