(ns parensail.interaction
  "Runs one job at a time beside the editor, and shows what each job reports.
  A running agent takes corrections from the queue at tool boundaries, but a
  correction never interrupts a write."
  (:require [clojure.string :as str]
            [parensail.attachment :as attachment]
            [parensail.client :as client]
            [parensail.terminal :as term]
            [parensail.views :as views])
  (:import [java.util.concurrent LinkedBlockingQueue ThreadPoolExecutor TimeUnit]))

(defn- preview-result [ui text]
  (when-not (or (#{"nil" "\"\""} text) (str/blank? text))
    (if (str/starts-with? text "Error:")
      (term/trace! ui "    !  " (subs text 6) "31")
      (let [line (-> text (str/replace #"\\[rn]" " ") (str/replace "\\\"" "\""))]
        (term/trace! ui "    →  " line)))))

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

(defn handle-event!
  "Shows one event of the running job. Called for each event by name, so a new
  definition applies to the next one."
  [{:keys [ui trace partial cells cell receipt command reported?] :as events}
   {:keys [type code title text error? action args exit out] :as event}]
  (when-not (#{:delta :output :usage} type) (finish! events))
  (let [compact? (= "compact" @trace)
        full? (= "full" @trace)]
    (when (and compact? (:title @cell) (not @reported?) (#{:command :edit :sources} type))
      (term/cell! ui (:title @cell) (:code @cell)))
    (case type
      :delta (do (when-not @partial
                   (term/status! ui "Writing")
                   (vreset! partial (term/stream ui)))
                 (@partial text))
      ;; The composer shows input, not each increment of generated tokens.
      :usage (when (and (:input event) (not= (:input event) (:input @(:activity ui))))
               (swap! (:activity ui) #(when % (assoc % :input (:input event))))
               (term/refresh! ui))
      :cell (do (vreset! cell {:code code :title title})
                (vreset! reported? false)
                (cond full? (do (when title (term/note! ui title)) (term/message! ui (str "  clj  " code)))
                      (and compact? (not title)) (term/cell! ui nil code)))
      :edit (do (vreset! reported? true)
                (swap! receipt record-event (select-keys event [:path :line :added :removed]))
                (swap! (:activity ui) #(-> % (update :files (fnil conj #{}) (:path event))
                                           (update :added (fnil + 0) (:added event))
                                           (update :removed (fnil + 0) (:removed event))))
                (when (or compact? full?) (term/change! ui event)))
      :command (let [label (str/join " " args)]
                 (vreset! command (term/compact-label label 240))
                 (term/status! ui (str "Running " (first args)))
                 (when compact? (term/trace! ui "    $  " label)))
      :output (when-not (= "quiet" @trace) (term/progress! ui text))
      :sources (do (vreset! reported? true)
                   (when (or (nil? @cell) (not= "quiet" @trace))
                     (term/sources! ui (:sources event) (nil? @cell))))
      :exit (do (vreset! reported? true)
                (swap! receipt record-event {:exit exit :command @command})
                (vreset! command nil)
                (when compact?
                  (term/command-result! ui exit
                                        (if (and (not (zero? exit)) (:workspace event))
                                          (str/replace out (str (:workspace event) "/") "")
                                          out))))
      :result (let [{:keys [code running? title]} @cell]
                (vreset! cell nil)
                (when-not error?
                  (when running? (swap! cells remember {:code code :result text}))
                  (cond
                    full? (term/message! ui (str "    →  " text))
                    (and compact? (str/starts-with? text "Error:"))
                    (do (when (and title (not @reported?)) (term/cell! ui title code))
                        (preview-result ui text))
                    (and compact? (not @reported?))
                    (if title (term/completed! ui title code text) (preview-result ui text))))
                (term/images! ui {:images (:images event)}))
      :host (term/status! ui (cond (:outside-sandbox action) "Host command"
                                   (:search action) (str "Searching " (:provider action))
                                   (:mcp action) "MCP" (:login action) "Waiting for the sign-in" (:GET action) "Fetching" :else "Working"))
      :notice (term/note! ui text)
      :status (do
                ;; Only model evaluations have a preceding proposal.
                (when (and (= text "Evaluating") @cell (not (:running? @cell)))
                  (vswap! cell assoc :running? true)
                  (swap! (:activity ui) update :cells inc))
                (term/status! ui (cond
                                   (and compact? title) (str "Preparing · " title)
                                   (and compact? (= text "Evaluating") (:title @cell)) (:title @cell)
                                   :else text)))
      nil)))

(defn events [ui verbose]
  (let [state {:ui ui :trace (atom (if verbose "full" "compact")) :partial (volatile! nil) :cells (atom [])
               :cell (volatile! nil) :receipt (atom {}) :command (volatile! nil) :reported? (volatile! false)}]
    (assoc state :event! #(handle-event! state %))))

(defrecord Task [label kind f]
  Runnable
  (run [_] (f)))

(defn queue [{:keys [^ThreadPoolExecutor runner]}]
  (.getQueue runner))

(defn steer!
  "Takes the corrections that the person sent since the agent's last action."
  [app]
  ;; Only consume ordinary prompts before the next explicitly queued task.
  ;; If the model is already finishing, the executor runs them as new turns.
  (let [^LinkedBlockingQueue items (queue app)]
    (loop [parts []]
      (let [item (.peek items)]
        (if (and (= :steer (:kind item)) (.remove items item))
          (recur (conj parts (:label item)))
          (when (seq parts) (attachment/prompt (str/join "\n\n" parts) @client/attachments)))))))

(defn begin [ui {:keys [verbose trace]}]
  (let [executor (ThreadPoolExecutor. 1 1 0 TimeUnit/SECONDS (LinkedBlockingQueue.) (.factory (Thread/ofVirtual)))
        ticker (Thread/startVirtualThread
                (fn []
                  (try (while (not (.isShutdown executor))
                         (Thread/sleep (if @(:activity ui) 160 500))
                         (term/tick! ui))
                       (catch InterruptedException _))))
        client (events ui verbose)]
    (when trace (reset! (:trace client) trace))
    (assoc client :runner executor :ticker ticker :active (atom {:generation 0}) :inspection (atom nil))))

(defn- withdraw-for-correction!
  "A correction never authorizes a request. It ends one that is still open."
  [{:keys [ui] :as app}]
  (when (and (:paused @(:activity ui)) (= :steer (:kind (.peek ^LinkedBlockingQueue (queue app)))))
    (client/tell! :withdraw :redirect)))

(defn pause! [{:keys [ui] :as app} on?]
  (term/pause! ui on?)
  (when on? (withdraw-for-correction! app)))

(defn dequeue! [app]
  ;; A task already taken by the runner can no longer be edited. A successful
  ;; remove transfers ownership to the editor, never to both callers.
  (let [items (queue app)
        item (last (filter #(#{:steer :follow-up} (:kind %)) items))]
    (when (and item (.remove ^LinkedBlockingQueue items item))
      (str (when (= :follow-up (:kind item)) "/queue ") (:label item)))))

(defn busy? [{:keys [^ThreadPoolExecutor runner]}]
  (or (pos? (.getActiveCount runner)) (not (.isEmpty (.getQueue runner)))))

(defn inspect! [{:keys [ui inspection]} f]
  ;; Read-only views never queue behind a long model turn or consume its replies.
  (when-let [pending @inspection] (future-cancel pending))
  (reset! inspection (future (try (f)
                                  (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))))
  nil)

(defn stop! [{:keys [^ThreadPoolExecutor runner active inspection]}]
  (when-let [pending @inspection] (future-cancel pending))
  (locking active
    ;; The executor may already have taken a task which hasn't yet registered
    ;; its thread. Invalidate those tasks as well as clearing the pending queue.
    (swap! active update :generation inc)
    (.clear (.getQueue runner))
    (when-let [^Thread thread (:thread @active)] (.interrupt thread)))
  (when (or (get-in @client/current [:operations "job/start"]) (seq (some-> @client/current :jobs deref)))
    (client/call! :cancel-work))
  nil)

(defn close! [{:keys [^ThreadPoolExecutor runner ^Thread ticker] :as app}]
  (.interrupt ticker)
  (stop! app)
  (.shutdown runner)
  (.awaitTermination runner 5 TimeUnit/SECONDS))

(defn- report! [{:keys [started cells files added removed]} ui]
  (when (pos? cells)
    (term/note! ui (str "  " (views/turn-summary {:elapsed (term/elapsed started) :cells cells :files (count files)
                                                  :added (or added 0) :removed (or removed 0)})))))

(defn- run-job! [{:keys [ui runner active trace] :as app} generation f]
  (when (locking active
          (when (= generation (:generation @active))
            (swap! active assoc :thread (Thread/currentThread))))
    (term/begin! ui (queue app))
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
          (when-not (= "quiet" @trace) (report! @(:activity ui) ui))
          ;; Esc after the work is done only skips the summary.
          (catch InterruptedException _)
          (finally
            (locking active (swap! active dissoc :thread))
            (term/finish! ui)))))))

(defn enqueue! [{:keys [ui ^ThreadPoolExecutor runner active] :as app} label kind f]
  (let [generation (:generation @active)]
    (.execute runner (->Task label kind (bound-fn [] (run-job! app generation f))))
    (when (= :steer kind) (withdraw-for-correction! app))
    (term/refresh! ui)))
