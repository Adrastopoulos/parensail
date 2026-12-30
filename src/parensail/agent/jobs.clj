(ns parensail.agent.jobs
  "Everything that runs beside the turns of a session, in one table: cells that
  take long, commands and agents. It goes on until it ends or somebody
  stops it by its ID. The model hears of an end, or of another notice, once: at
  the next tool boundary of a turn that runs, or else in a turn that it wakes."
  (:require [clojure.string :as str]
            [parensail.workspace.command-line :as command-line]
            [parensail.workspace.failure :as failure]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process]
            [parensail.workspace.output :as output]
            [parensail.security.permissions :as permissions]))

(def ^:private entry-limit 64)
(def stop-limit-ms "How long a stop waits for work to react." 5000)
(def ^:private page-size 8000)
(def ^:private log-news "What the model gets of a log without asking, in bytes." 4000)
(def ^:private report-news "The same of a text that was written for it." 16000)

(defn open
  "A table with :entries by ID, and with the :news that the model has not heard, in the
  order in which they came: :id and :text, or for an entry that ended only its :id."
  [event!]
  (atom {:generation 0 :entries {} :news [] :event! event!}))

(defn connect!
  "Sends the events of a table to the session that has it now."
  [jobs event!]
  (swap! jobs assoc :event! event!))

(defn new-id [] (subs (str (random-uuid)) 0 8))

(defn- without
  "The table without the news of these IDs."
  [table & ids]
  (update table :news #(filterv (comp not (set ids) :id) %)))

(defn- with-news [table {:keys [id] :as item}] (update (without table id) :news conj item))

(defn- news-of? [{:keys [news]} id] (boolean (some #(= id (:id %)) news)))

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
  (cond-> (select-keys entry [:id :label :state :exit]) kind (assoc :kind kind)))

(defn listing [jobs]
  (mapv summary (sort-by :started (vals (:entries @jobs)))))

(defn running
  "How many entries have not ended."
  [jobs]
  (count (filter #(= :running (:state %)) (vals (:entries @jobs)))))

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
    (let [{:keys [state output errors] :as entry} (entry! jobs id)
          value (merge (summary entry)
                       (when output (if offset (output/page output offset page-size) {:out (output/excerpt output page-size)})))]
      (if (= state :running)
        (if-let [progress (progress-text entry)] (assoc value :progress progress) value)
        (do (when collect? (swap! jobs without id))
            (cond-> value (not (str/blank? errors)) (assoc :err errors)))))))

;; News for the model

(defn news?
  "Whether there are news, or news about this ID."
  ([jobs] (boolean (seq (:news @jobs))))
  ([jobs id] (news-of? @jobs id)))

(defn told?
  "Whether a job has ended and the model has heard of it. One that the table no
  longer has is old."
  [jobs id]
  (let [table @jobs]
    (and (not= :running (get-in table [:entries id :state])) (not (news-of? table id)))))

(defn untell!
  "The model has this from elsewhere, or need not hear it any more."
  [jobs id]
  (swap! jobs without id)
  nil)

(defn closed?
  "Whether the session of this table has ended."
  [jobs]
  (boolean (:closed? @jobs)))

(defn- gentle
  "How the model hears of a success that need not wake it, or nil for any other end."
  [{:keys [on-success state]}]
  (when (= :finished state) on-success))

(defn ready
  "The IDs of the news that nobody has told the model, and that wake it."
  [jobs]
  (let [{:keys [news entries]} @jobs]
    (into [] (comp (remove #(and (nil? (:text %)) (gentle (entries (:id %))))) (map :id)) news)))

(defn- tell-event! [jobs id text]
  (when-let [event! (:event! @jobs)] (event! {:type :job-ready :id id :wake? true :text text})))

(defn note!
  "One notice for the model, which code of the core made. It waits for the next
  result or prompt. The same id again replaces a notice that the model has not got."
  [jobs notice]
  (locking jobs (swap! jobs with-news (select-keys notice [:id :text])) (signal! jobs)))

(defn tell!
  "The same, and wakes the chat if it rests."
  [jobs {:keys [id] :as notice}]
  (note! jobs notice)
  (tell-event! jobs id nil))

(defn- seconds [{:keys [started ended]}]
  (when (and started ended) (str " after " (quot (- ended started) 1000000000) " s")))

(defn- headline [{:keys [id kind label state exit] :as entry}]
  (str (str/capitalize (name (or kind :job))) " " id " (" label ") " (name state)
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
    (let [[{:keys [news entries]}] (swap-vals! jobs assoc :news [])]
      (not-empty (str/join "\n\n" (for [{:keys [id text]} news] (or text (report (entries id)))))))))

;; Entries

(defn- room
  "The entries of a table with space for one more."
  [{:keys [entries] :as table}]
  ;; Do not retain output forever or discard an unread notification to make space.
  (if (< (count entries) entry-limit)
    entries
    (if-let [old (first (sort-by :started (remove #(or (news-of? table (:id %)) (= :running (:state %))) (vals entries))))]
      (dissoc entries (:id old))
      entries)))

(def ^:private silent-ms
  "How long a job can bring nothing before the model hears of that. The next time is
  after twice as long, so that a long job does not start one turn after the other. A
  job that is silent on purpose has a longer :silent-ms."
  (* 10 60 1000))

(defn- watch-silence!
  "Tells the model when a job that prints brings nothing for a long time. It can hang,
  or wait for something that nobody noticed."
  [jobs id]
  (let [silent-ms (max (long silent-ms) (long (or (get-in @jobs [:entries id :silent-ms]) 0)))
        signs #(let [{:keys [state output] :as entry} (get-in @jobs [:entries id])]
                 (when (and (= :running state) (not (closed? jobs))) [(output/total output) (progress-text entry)]))]
    (Thread/startVirtualThread
     (fn []
       (loop [seen (signs), since (System/nanoTime), limit (long silent-ms)]
         (when seen
           (Thread/sleep (long (min 5000 (quot silent-ms 10))))
           (let [now (signs), silent (quot (- (System/nanoTime) since) 1000000)]
             (cond
               (nil? now) nil
               (not= now seen) (recur now (System/nanoTime) (long silent-ms))
               (< silent limit) (recur seen since limit)
               :else (let [{:keys [kind label]} (get-in @jobs [:entries id])]
                       (tell! jobs {:id (str "silent-" id)
                                    :text (str (str/capitalize (name kind)) " " id " (" label ") has had no output for " (quot silent 60000)
                                               " minutes and still runs. Find out whether it works or waits for something, such as its place in a queue."
                                               " tail, grep and a file hide what a command says before its end.")})
                       (recur seen since (* 2 limit)))))))))))

(defn add!
  "Registers something that runs. :kind is :cell, :command, :message or :agent.
  :stop! ends it, waits for that, and returns false if it does not react. :kill!
  ends its processes then. :progress is text, or a function for it.
  :output is an output, if it prints. With another :state it is only kept to be read."
  [jobs {:keys [id label] :as entry}]
  (let [entry (merge {:id (or id (new-id)) :state :running :started (System/nanoTime)} entry
                     {:label (subs label 0 (min 200 (count label)))})]
    (swap! jobs #(assoc % :entries (assoc (room %) (:id entry) entry)))
    (when (and (= :running (:state entry)) (:output entry)) (watch-silence! jobs (:id entry)))
    entry))

(defn end!
  "Ends an entry once, with :state :finished, :failed or :stopped and what else
  there is: :exit, :out, :errors, or the :cause of a failure. The model hears of it unless quiet?.
  :on-success of the entry can be :later, so that a success waits for the next turn, or
  :silent. Every other end wakes the chat."
  ([jobs id result] (end! jobs id result false))
  ([jobs id result quiet?]
   (when-let [entry (locking jobs
                      (let [entry (get-in @jobs [:entries id])]
                        (when (= :running (:state entry))
                          (let [final (-> entry (dissoc :progress :stop! :kill!) (merge (with-text result id)))
                                final (assoc final :ended (System/nanoTime))]
                            (swap! jobs #(cond-> (without (assoc-in % [:entries id] final) (str "silent-" id))
                                           (not (or quiet? (= :silent (gentle final)))) (with-news {:id id})))
                            (signal! jobs)
                            final))))]
     (when-let [event! (:event! @jobs)]
       (event! (cond-> {:type :job-ready :id id :wake? (not (or quiet? (gentle entry)))}
                 ;; An agent tells of its end itself.
                 (not= :agent (:kind entry))
                 (assoc :ended (assoc (select-keys entry [:label :state :exit]) :nanos (- (:ended entry) (:started entry))
                                      :cause (or (:cause entry) (:errors entry)))))))
     entry)))

(defn wait!
  "Waits until one of ids has ended or has a notice, and returns those that have.
  Returns [] after ms, if there is a limit, or at once when the person has a message
  for the turn."
  [jobs ids ms]
  (let [found (fn [] (let [table @jobs]
                       (filterv #(or (news-of? table %) (not= :running (get-in table [:entries % :state]))) ids)))]
    (wait-for! jobs #(or (pressing? jobs) (seq (found))) (if ms (timer ms) (constantly nil)))
    (found)))

;; Cells

(def ^:private news-grace-ms 1000)

(defn run-cell!
  "Runs work on a thread of its own and waits for it: at most ms milliseconds, or
  to its end without ms, and never while the person has a message for the turn. A wait
  that patient? allows to be long also ends with news that would wake the chat. ms
  does not count the milliseconds that paused gives. Returns {:value v}, {:error e}, or nil when it goes on, then as
  an entry that ends with (ending outcome). An interrupt of the caller stops the work.
  Without ms, quiet-left tells the milliseconds after which the work counts as stuck,
  or nil while the person is asked. Then it is stopped, and the result is :stuck."
  [jobs {:keys [ms patient? paused quiet-left away! ending] :as entry} work]
  (let [outcome (atom nil)
        commands (atom #{})
        kill! #(run! process/terminate! @commands)
        thread (.unstarted (Thread/ofVirtual)
                           (bound-fn []
                             (reset! outcome (binding [host/*commands* commands]
                                               (try {:value (work)} (catch Throwable e {:error e}))))
                             (signal! jobs)))
        stop! (fn []
                (.interrupt thread)
                (.join thread)
                (not (:runs-on (ex-data (some-> @outcome :error ex-cause)))))
        started (System/nanoTime)
        left (when ms (timer ms))
        remaining (fn [] (if left (+ (left) (paused)) (when quiet-left (quiet-left))))
        end-now! #(when (= ::late (process/bounded stop-limit-ms stop! ::late)) (Thread/startVirtualThread kill!))]
    (.start thread)
    (try
      (let [over? #(or @outcome (pressing? jobs))]
        (when (and (wait-for! jobs #(or (over?) (and patient? (seq (ready jobs)))) remaining) (not (over?)))
          ;; The cell can wait for just this news, and is about to end.
          (wait-for! jobs over? (timer news-grace-ms))))
      (catch InterruptedException e
        (end-now!)
        (throw e)))
    (or @outcome
        (when-not (or ms (pressing? jobs)) (end-now!) :stuck)
        (let [id (:id (add! jobs (-> entry (dissoc :ms :patient? :paused :quiet-left :away! :ending) (assoc :stop! stop! :kill! kill! :started started))))]
          (away!)
          (Thread/startVirtualThread (fn [] (.join thread) (end! jobs id (ending @outcome))))
          nil))))

;; Commands

(defn- run-job [run]
  (try
    (let [{:keys [exit out err cause]} (run)]
      (cond-> {:state (if (and exit (not (zero? exit))) :failed :finished)}
        exit (assoc :exit exit) out (assoc :out out) (not (str/blank? err)) (assoc :errors err) cause (assoc :cause cause)))
    (catch InterruptedException _ {:state :stopped})
    (catch Exception e {:state :failed :errors (or (ex-message e) "Job failed.")})))

(defn start!
  "Starts a job. prepare asks for permission on the calling thread, and returns the
  function that runs in the background, with a function that takes progress."
  [{:keys [background event! wake?]} {:keys [kind label] :as entry} prepare]
  (when permissions/*unattended*
    (throw (ex-info "Background work cannot outlive a timed turn. Run the command directly." {})))
  (let [{:keys [generation entries]} @background]
    (when (<= entry-limit (count (filter #(= :running (:state %)) (vals entries))))
      (throw (ex-info (str "There are " entry-limit " active jobs. Finish or stop one before starting another.") {})))
    (let [run (prepare)
          id (or (:id entry) (new-id))
          progress (volatile! nil)
          commands (atom #{})
          quiet? (not (and wake? (wake?)))
          thread (.unstarted (Thread/ofVirtual) #(end! background id (binding [host/*commands* commands] (run-job (fn [] (run (fn [text] (vreset! progress text)))))) quiet?))
          entry (assoc entry :id id :kind (or kind :command) :label label :progress progress
                       :stop! #(do (.interrupt thread) (.join thread)) :kill! #(run! process/terminate! @commands))]
      ;; Stop can race a permission question. Do not start a process after
      ;; stop, or let it finish before it can be found by its caller.
      (locking background
        (when (or (not= generation (:generation @background)) (:closed? @background) (Thread/interrupted))
          (throw (InterruptedException.)))
        (let [entry (add! background entry)]
          (event! {:type :notice :text (str "Job " id " started · (jobs \"" id "\")")})
          (.start thread)
          (summary entry))))))

(defn- unresponsive [{:keys [id label kind]}]
  (if (= :agent kind)
    (str "Agent " id " has not ended yet. It still saves its work.")
    (str (str/capitalize (name kind)) " " id " (" label ") did not react to its stop. Its processes were ended.")))

(defn- end-all!
  "Stops running entries. The one who asks for that knows it, so it is no news.
  Ends the processes of those that do not react, and returns these entries. An
  entry is :stopping? until its work has ended."
  [jobs entries]
  (let [ended (System/nanoTime)
        quiet #(-> % (cond-> (= :running (:state %)) (assoc :state :stopped :ended ended :stopping? true)) (dissoc :progress :stop! :kill!))
        stops (do (swap! jobs (fn [now]
                                (reduce (fn [now {:keys [id]}] (without (update-in now [:entries id] quiet) id (str "silent-" id))) now entries)))
                  (signal! jobs)
                  ;; At the same time, because each can take a moment to end.
                  (mapv (fn [{:keys [stop!] :as entry}] [entry (future (when stop! (stop!)))]) entries))
        left (timer stop-limit-ms)
        stuck (into [] (keep (fn [[entry stop]] (when (false? (deref stop (max 0 (left)) false)) entry))) stops)]
    (doseq [{:keys [kill! kind] :as entry} stuck]
      (when kill! (Thread/startVirtualThread kill!))
      ;; The end of a cell tells this itself.
      (when-let [event! (and (not= :cell kind) (:event! @jobs))] (event! {:type :notice :text (unresponsive entry)})))
    ;; At the end of the chat, what did not react stays open for the next start.
    (let [open (if (closed? jobs) (set (map :id stuck)) #{})]
      (swap! jobs update :entries #(reduce (fn [found id] (update found id dissoc :stopping?)) % (remove open (map :id entries)))))
    stuck))

(defn stop! [jobs id]
  (let [stuck (end-all! jobs [(entry! jobs id)])]
    (cond-> (summary (entry! jobs id)) (seq stuck) (assoc :note (unresponsive (first stuck))))))

(defn cancel!
  "Stops everything in the table. Nothing that waits for a permission can start
  later. Returns the entries that did not react."
  [jobs close?]
  (let [state (locking jobs
                (swap! jobs #(cond-> (assoc (update % :generation inc) :news []) close? (assoc :closed? true))))]
    (end-all! jobs (vals (:entries state)))))

(defn- start-command! [{:keys [commands approve command-timeout-seconds] :as session} args]
  (let [options (when (map? (last args)) (last args))
        argv (host/argv (if options (butlast args) args))
        dir (host/directory session (get options "dir"))
        outside? (get options "host" false)
        end (get options "end" "act")
        quiet (get options "quiet-minutes")
        id (new-id)
        log (output/open id)]
    (when-not (boolean? outside?) (throw (ex-info "Use :host true or false." {:argument true})))
    (when-not (or (nil? quiet) (and (number? quiet) (< 0 quiet 100000))) (throw (ex-info "Give :quiet-minutes as a number." {:argument true})))
    (when-not (#{"act" "know"} end) (throw (ex-info "Use :end :act or :know." {:argument true})))
    (when (and outside? (not commands)) (throw (ex-info "Host commands are disabled." {})))
    (start! session {:id id :kind :command :label (command-line/text argv) :output log :on-success (when (= "know" end) :later)
                     :silent-ms (when quiet (long (* 60000 quiet)))}
            (fn []
              (let [run (if outside?
                          (do (host/approve! approve {:outside-sandbox argv :cwd dir})
                              (fn [_] (host/execute (host/command dir argv) {:log log} command-timeout-seconds)))
                          (host/project-task (assoc session :log log) dir argv))]
                ;; The log has both streams in their order.
                (fn [progress!] (let [result (run progress!)] (assoc (select-keys result [:exit :err]) :cause (failure/cause result)))))))))

(defn- result-operation [background]
  {"job/result" {:example "(job/result \"1a2b3c4d\")" :usage (str "(job/result id) state, :exit, start and end of :out, and what went to :err."
                                                                  " (job/result id offset) a page of :out from there; pass :next for more")
                 :invoke (fn ([id] (result background id nil true)) ([id offset] (result background id offset true)))}})

(defn operations
  "wakes? tells whether the session can start a turn by itself. Without that,
  nothing may go on after a turn, and only cut output is in the table."
  [{:keys [background commands wakes?] :as session}]
  (cond-> (result-operation background)
    wakes? (assoc "job/start" {:usage (str "(job/start \"shell line\") or (job/start program arg ...) starts a sandboxed command and returns :id."
                                           " Optional final map {:dir path" (when commands " :host true") "}."
                                           " Its end is told to you and wakes you. With :end :know a success waits for your next turn."
                                           " After 10 minutes without output you hear of that, unless you give :quiet-minutes. Jobs end with the session.")
                               :invoke (fn [& args] (start-command! session args))}
                  "job/wait" {:example "(job/wait \"1a2b3c4d\")"
                              :usage (str "(job/wait id ...) waits until one of these jobs has ended, and returns the (job/result id) of those that have."
                                          " Give this cell a long wait, up to 600000. It ends early if something else needs you.")
                              :invoke (fn [& ids]
                                        (when (empty? ids) (throw (ex-info "Give the ID of a job." {:argument true})))
                                        (run! #(entry! background %) ids)
                                        (mapv #(result background % nil true) (wait! background ids nil)))}
                  "job/list" {:usage "(job/list) long cells, commands and agents of this session, also the last that ended"
                              :invoke #(listing background)}
                  "job/stop" {:usage "(job/stop id) stop one of them" :invoke (partial stop! background)})))
