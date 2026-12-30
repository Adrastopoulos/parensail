(ns parensail.ui.interaction
  "Runs one job at a time beside the editor, and shows what each job reports.
  A running agent takes corrections from the queue at tool boundaries, but a
  correction never interrupts a write."
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]
            [parensail.ui.views :as views])
  (:import [java.util.concurrent BlockingQueue LinkedBlockingQueue PriorityBlockingQueue ThreadPoolExecutor TimeUnit]
           [java.util.concurrent.atomic AtomicLong]))

(defn- remember [recent cell]
  (let [cells (conj recent cell)]
    (if (> (count cells) 20) (into [] (next cells)) cells)))

(defn- record-event [state item]
  (let [items (:items state [])
        trim? (= 40 (count items))]
    (cond-> (assoc state :items (conj (if trim? (into [] (next items)) items) item)
                   :since-edit? (boolean (:path item)))
      trim? (update :omitted (fnil inc 0)))))

(defn finish!
  "Ends the reply that is being shown, if any."
  [{:keys [partial]}]
  (when-let [flush @partial] (vreset! partial nil) (flush nil)))

(defn- running-cell
  "The open cell with this ID. Several can run at the same time."
  [{:keys [open]} id]
  (some #(when (= id (:id %)) %) @open))

(defn- update-cell! [{:keys [open]} id f & args]
  (vswap! open (partial mapv #(if (= id (:id %)) (apply f % args) %))))

(defn- close-cell! [{:keys [open]} id]
  (vswap! open (partial filterv #(not= id (:id %)))))

(defn- show-pending!
  "Changes and failures inside running cells show at once, below what is final."
  [{:keys [ui open trace]}]
  (when (= "compact" @trace)
    (term/preview! ui (mapcat (fn [{:keys [title code blocks]}]
                                (when (seq blocks) (cons [:step {:mark :open :title (or title (str "clj " code))}] blocks)))
                              @open))))

(defn- record! [{:keys [ui] :as events} id kind body]
  (if (running-cell events id)
    (do (update-cell! events id update :blocks (fnil conj []) [kind body])
        (show-pending! events))
    (term/work! ui kind body)))

(defn- commit!
  "Moves a cell that ran, with what it did, into the conversation."
  [{:keys [ui] :as events} {:keys [id title code blocks command commands started]} result {:keys [failed stopped? running]}]
  (close-cell! events id)
  (let [changes (filter #(= :change (first %)) blocks)
        ;; One change needs no heading of its own.
        single (when (and (= 1 (count changes)) (not stopped?) (not failed) (not running)) (second (first changes)))]
    (show-pending! events)
    (term/work! ui :step (views/step {:title title :code code :result result :failed (or failed false) :stopped? stopped? :running running :change single
                                      :command (when command
                                                 (str command (when (> commands 1) (str "  +" (dec commands) " more"))))
                                      :note (when started (term/brief (- (term/clock ui) started)))}))
    ;; A failed step shows its cause itself. In another step, the cell dealt with it.
    (doseq [[kind body] blocks :when (not (and failed (= kind :failure)))]
      (term/work! ui kind (cond-> body
                            (and single (= kind :change)) (assoc :bare? true)
                            (= kind :failure) (assoc :handled? (not (or stopped? running))))))))

(defn- command-text
  "A command as the person reads it: without a change to the directory where it
  starts anyway, and with ~ for the home directory."
  [args]
  (let [workspace (get-in @client/current [:settings :workspace])
        home (or (System/getProperty "parensail.home") (System/getProperty "user.home"))
        text (str/join " " args)
        start (when workspace
                (some #(when (str/starts-with? text %) %)
                      (for [quote ["" "'" "\""], end [" && " "; "]] (str "cd " quote workspace quote end))))]
    (str/replace (subs text (count start)) (str home "/") "~/")))

(defn handle-event!
  "Shows one event of the running job. Called for each event by name, so a new
  definition applies to the next one."
  [{:keys [ui trace partial cells open receipt command] :as events}
   {:keys [type id code title text error? failed action args exit out] cell-id :cell :as event}]
  (when-not (#{:delta :notice :output :usage :writing} type) (finish! events))
  (let [cell (running-cell events cell-id)
        compact? (= "compact" @trace)
        full? (= "full" @trace)]
    (case type
      :delta (do (when-not @partial
                   (term/status! ui "Writing")
                   (vreset! partial (term/stream ui)))
                 (@partial text))
      ;; The composer shows input, not each increment of generated tokens.
      :usage (when (and (:input event) (not= (:input event) (:input @(:activity ui))))
               (swap! (:activity ui) #(when % (assoc % :input (:input event))))
               (term/refresh! ui))
      :cell (do (vswap! open conj {:id id :code code :title title})
                (when full?
                  (when title (term/note! ui title))
                  (term/message! ui (str "clj  " code))))
      :edit (do (swap! receipt record-event (select-keys event [:path :line :added :removed]))
                (swap! (:activity ui) #(-> % (update :files (fnil conj #{}) (:path event))
                                           (update :added (fnil + 0) (:added event))
                                           (update :removed (fnil + 0) (:removed event))))
                (let [change (dissoc event :type :cell)]
                  (cond full? (term/work! ui :change change)
                        compact? (record! events cell-id :change change))))
      :command (let [label (command-text args)
                     short (term/compact-label label 240)]
                 (if cell
                   (update-cell! events cell-id #(-> % (assoc :command short) (update :commands (fnil inc 0))))
                   (vreset! command short))
                 (term/status! ui (str "Running " label))
                 (when (and compact? (not cell)) (term/trace! ui "  $  " label)))
      ;; A count that starts at one would flicker for short cells.
      :writing (when (> (:lines event) 4) (term/progress! ui (str (:lines event) " lines")))
      :output (when-not (= "quiet" @trace) (term/progress! ui text))
      :sources (when (or (nil? cell) (not= "quiet" @trace))
                 (term/sources! ui (:sources event) (nil? cell)))
      :exit (let [label (if cell (:command cell) @command)]
              (swap! receipt record-event {:exit exit :command label})
              (when-not cell (vreset! command nil))
              (when (and compact? (not (zero? exit)))
                ;; The tail usually has the cause; a traceback header alone rarely helps.
                (let [out (if-let [workspace (:workspace event)] (str/replace out (str workspace "/") "") out)]
                  (record! events cell-id :failure {:command (or label "Command") :exit exit
                                                    :lines (vec (take-last 3 (remove str/blank? (str/split-lines out))))}))))
      :result (let [{:keys [code running?] :as cell} (running-cell events id)]
                (when (and running? (not error?)) (swap! cells remember {:code code :result text}))
                (cond
                  (and compact? cell) (commit! events cell text {:failed failed :stopped? (or error? (not running?)) :running (:running event)})
                  (and full? (not error?)) (term/message! ui (str "→  " text)))
                (close-cell! events id)
                (when-not error? (term/images! ui {:images (:images event)})))
      :host (term/status! ui (cond (:outside-sandbox action) "Host command"
                                   (:search action) (str "Searching " (:provider action))
                                   (:mcp action) "MCP" (:login action) "Waiting for the sign-in" (:GET action) "Fetching" :else "Working"))
      :notice (term/note! ui text)
      :job-ready (when-let [{:keys [nanos] :as ended} (:ended event)]
                   (term/work! ui :step (views/ended (assoc ended :note (term/brief nanos)))))
      ;; The cut-off reply stays on the screen, so tell why it appears again.
      :retry (do (when (:shown? event) (term/note! ui text))
                 (term/status! ui text))
      :status (do
                ;; Only model evaluations have a preceding proposal.
                (when (and (= text "Evaluating") cell (not (:running? cell)))
                  (update-cell! events cell-id assoc :running? true :started (term/clock ui))
                  (swap! (:activity ui) update :cells inc))
                (term/status! ui (cond
                                   (and compact? title) (str "Writing code · " title)
                                   (and compact? (= text "Evaluating") (:title cell)) (:title cell)
                                   :else text)))
      nil)))

(defn events [ui verbose]
  (let [state {:ui ui :trace (atom (if verbose "full" "compact")) :partial (volatile! nil) :cells (atom [])
               :open (volatile! []) :receipt (atom {}) :command (volatile! nil)}]
    (assoc state :event! #(handle-event! state %))))

(defonce ^:private ^AtomicLong numbers (AtomicLong.))

;; What the person sent comes before what the background has to tell.
(defrecord Task [label kind f number]
  Runnable
  (run [_] (f))
  Comparable
  (compareTo [_ other]
    (compare [(= :background kind) number] [(= :background (:kind other)) (:number other)])))

(defn queue
  "What waits for the current work, in its order."
  [{:keys [^ThreadPoolExecutor runner]}]
  (sort (.toArray (.getQueue runner))))

(declare enqueue!)

(defn- tell-waiting!
  "Tells the core whether a message waits for the turn. A cell that runs then goes
  on in the background, and the turn takes the message."
  [app]
  (client/tell! :waiting (boolean (some #(= :steer (:kind %)) (take-while #(not= :command (:kind %)) (queue app))))))

(defn steer!
  "Takes the corrections that the person sent since the agent's last action."
  [{:keys [^ThreadPoolExecutor runner] :as app}]
  ;; A command that waits, such as (cd), changes what a later message is about. If
  ;; the model is already finishing, the executor runs the messages as new turns.
  (let [items (filter #(= :steer (:kind %)) (take-while #(not= :command (:kind %)) (queue app)))
        parts (vec (for [item items :when (.remove (.getQueue runner) item)] (:label item)))]
    (tell-waiting! app)
    (when (seq parts) (attachment/prompt (str/join "\n\n" parts) @client/attachments))))

(defn- one-at-a-time ^ThreadPoolExecutor [^BlockingQueue queue]
  (ThreadPoolExecutor. 1 1 0 TimeUnit/SECONDS queue (.factory (Thread/ofVirtual))))

(defn begin [ui {:keys [verbose trace]}]
  (let [executor (one-at-a-time (PriorityBlockingQueue.))
        ticker (Thread/startVirtualThread
                (fn []
                  (try (while (not (.isShutdown executor))
                         (Thread/sleep (if @(:activity ui) 160 500))
                         (term/tick! ui))
                       (catch InterruptedException _))))
        client (events ui verbose)]
    (when trace (reset! (:trace client) trace))
    (assoc client :runner executor :forms (one-at-a-time (LinkedBlockingQueue.)) :form (atom nil) :asides (atom #{}) :ticker ticker :active (atom {:generation 0}))))

(defn- withdraw-for-correction!
  "A correction never authorizes a request. It ends one that is still open."
  [{:keys [ui] :as app}]
  (when (and (:paused @(:activity ui)) (= :steer (:kind (first (queue app)))))
    (client/tell! :withdraw :redirect)))

(defn pause! [{:keys [ui] :as app} on?]
  (term/pause! ui on?)
  (when on? (withdraw-for-correction! app)))

(defn dequeue! [{:keys [^ThreadPoolExecutor runner] :as app}]
  ;; A task already taken by the runner can no longer be edited. A successful
  ;; remove transfers ownership to the editor, never to both callers.
  (when-let [item (last (filter #(#{:steer :follow-up} (:kind %)) (queue app)))]
    (when (.remove (.getQueue runner) item)
      (tell-waiting! app)
      (if (= :follow-up (:kind item)) (str "(queue " (commands/quoted (:label item)) ")") (:label item)))))

(defn send-now!
  "Sends the messages that wait to the turn that runs, without waiting for the
  end of what the model writes. Queued turns become messages too."
  [{:keys [ui ^ThreadPoolExecutor runner] :as app}]
  (let [waiting (vec (take-while #(not= :command (:kind %)) (queue app)))]
    (doseq [{:keys [kind label] :as item} waiting
            :when (and (= :follow-up kind) (.remove (.getQueue runner) item))]
      (term/echo! ui label)
      (enqueue! app label :steer #(client/prompt! label)))
    (when (some #(#{:steer :follow-up} (:kind %)) waiting)
      (client/tell! :now))
    nil))

(defn busy? [{:keys [^ThreadPoolExecutor runner]}]
  (or (pos? (.getActiveCount runner)) (not (.isEmpty (.getQueue runner)))))

(defn rests?
  "Whether nothing runs or waits here that would end with this process."
  [{:keys [^ThreadPoolExecutor forms asides] :as app}]
  (and (not (busy? app)) (zero? (.getActiveCount forms)) (.isEmpty (.getQueue forms)) (empty? @asides)))

(defn form!
  "Runs what the person typed, beside the agent and never behind its turn.
  Returns a promise that is delivered at the end."
  [{:keys [ui ^ThreadPoolExecutor forms form]} f]
  (let [done (promise)]
    (.execute forms
              (bound-fn []
                ;; A turn that runs or starts meanwhile has the activity line.
                (compare-and-set! (:activity ui) nil {:started (System/nanoTime) :phase "Evaluating" :cells 0 :form done})
                (reset! form (Thread/currentThread))
                (try (f)
                     (catch InterruptedException _ (term/note! ui "Stopped."))
                     (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e)))
                     (finally
                       (reset! form nil)
                       (Thread/interrupted)
                       (swap! (:activity ui) #(when-not (= done (:form %)) %))
                       (deliver done true)
                       (term/refresh! ui)))))
    done))

(defn beside!
  "Runs f beside the agent, the forms and other such work, until it ends or the
  person stops all work."
  [{:keys [ui asides]} f]
  (let [run (bound-fn []
              (try (f)
                   (catch InterruptedException _ (term/note! ui "Side question stopped."))
                   (catch clojure.lang.ExceptionInfo e (term/error! ui (str "Side question: " (ex-message e))))
                   (finally (swap! asides disj (Thread/currentThread)))))
        thread (.unstarted (Thread/ofVirtual) ^Runnable run)]
    (swap! asides conj thread)
    (.start thread)))

(defn settle-forms!
  "Waits for the forms that the person has typed so far."
  [{:keys [^ThreadPoolExecutor forms]}]
  (.get (.submit forms ^Runnable (fn []))))

(defn end-turn!
  "Ends the turn that runs, the form that the person typed and all that waits.
  What went to the background goes on."
  [{:keys [^ThreadPoolExecutor runner active form asides] :as app}]
  (run! #(.interrupt ^Thread %) @asides)
  ;; (stop) is a form too, and must not interrupt itself.
  (when-let [^Thread thread @form]
    (when-not (identical? thread (Thread/currentThread)) (.interrupt thread)))
  (locking active
    ;; The executor may already have taken a task which hasn't yet registered
    ;; its thread. Invalidate those tasks as well as clearing the pending queue.
    (swap! active update :generation inc)
    (.clear (.getQueue runner))
    (when-let [^Thread thread (:thread @active)] (.interrupt thread)))
  (tell-waiting! app)
  nil)

(defn stop!
  "Ends everything, also in the background."
  [app]
  (end-turn! app)
  (client/call! :cancel-work)
  nil)

(defn close! [{:keys [^ThreadPoolExecutor runner ^ThreadPoolExecutor forms ^Thread ticker] :as app}]
  (.interrupt ticker)
  (end-turn! app)
  (.shutdown forms)
  (.shutdown runner)
  (.awaitTermination runner 5 TimeUnit/SECONDS))

(defn- report! [{:keys [started cells files added removed]} ui]
  (when (pos? cells)
    (term/summary! ui (views/turn-summary {:elapsed (term/elapsed started) :cells cells :files (count files)
                                           :added (or added 0) :removed (or removed 0)}))))

(defn- run-job! [{:keys [ui runner active trace open] :as app} generation f]
  (when (locking active
          (when (= generation (:generation @active))
            (swap! active assoc :thread (Thread/currentThread))))
    ;; This can be the message that waited.
    (tell-waiting! app)
    (term/begin! ui #(queue app))
    (try
      (f)
      (catch InterruptedException _
        (finish! app) (term/note! ui "Stopped."))
      (catch clojure.lang.ExceptionInfo e
        (finish! app)
        (when (:declined (ex-data e)) (.clear (.getQueue ^ThreadPoolExecutor runner)))
        (term/error! ui (ex-message e)))
      (finally
        (try
          (finish! app)
          ;; An image or a link that stops can lose the result of a cell.
          (doseq [cell @open]
            (when (= "compact" @trace) (commit! app cell "Interrupted" {:stopped? true})))
          (vreset! open [])
          (when-not (= "quiet" @trace) (report! @(:activity ui) ui))
          ;; Esc after the work is done only skips the summary.
          (catch InterruptedException _)
          (finally
            (locking active (swap! active dissoc :thread))
            (term/finish! ui)))))))

(defn enqueue! [{:keys [ui ^ThreadPoolExecutor runner active] :as app} label kind f]
  (let [generation (:generation @active)]
    (.execute runner (->Task label kind (bound-fn [] (run-job! app generation f)) (.incrementAndGet numbers)))
    (when (= :steer kind)
      (withdraw-for-correction! app)
      (tell-waiting! app))
    (term/refresh! ui)))
