(ns parensail.interaction
  "JLine is the only input reader. The serial worker can take corrections from
  its queue at tool boundaries, but never interrupts a write to apply one."
  (:require [clojure.string :as str]
            [parensail.terminal :as term])
  (:import [java.util.concurrent LinkedBlockingQueue ThreadPoolExecutor TimeUnit]))

(defn- request-text [{:keys [cell outside-sandbox GET mcp tool arguments read-only-review model] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    outside-sandbox (str "Run on host: " (str/join " " (map pr-str outside-sandbox)))
    GET (str "HTTP GET " (pr-str GET))
    mcp (str "MCP " (name mcp) " · " (or tool "list tools") (when arguments (str " " (pr-str arguments))))
    read-only-review (str "Start read-only reviewer " model ": " read-only-review)
    :else (pr-str action)))

(defn decide! [pending id answer]
  (when-let [{:keys [token decision action] :as request} @pending]
    (when (and (or (nil? id) (= id token))
               (not (and (:cell action) (= answer :session)))
               (compare-and-set! pending request nil))
      (deliver decision answer)
      true)))

(defn- redirect! [pending queue]
  ;; A correction never authorizes a request. Check both when the request
  ;; appears and when a message arrives so neither can miss the other.
  (when (:steer? (.peek ^LinkedBlockingQueue queue))
    (decide! pending nil :redirect)))

(defn- ask! [ui pending queue action]
  (let [token (subs (str (random-uuid)) 0 4)
        request {:token token :decision (promise) :action action}]
    (reset! pending request)
    (try
      (when-not (redirect! pending queue)
        (term/message! ui (str (request-text action) "\n  /allow " token "  ·  /deny " token
                               (when-not (:cell action) (str "  ·  /allow " token " session")))))
      (case (term/await-approval! ui (if (:cell action) "Cell approval" "Action approval")
                                  (:decision request))
        :redirect (throw (ex-info "Not run. The user redirected the task." {:redirected true}))
        :skip (throw (ex-info "Skipped by the user. Continue without this action." {}))
        @(:decision request))
      (finally (compare-and-set! pending request nil)))))

(defn- preview-result [ui text]
  (when-not (or (#{"nil" "\"\""} text) (str/blank? text))
    (if (str/starts-with? text "Error:")
      (term/trace! ui "    !  " (subs text 6) "31")
      (let [line (-> text (str/replace #"\\[rn]" " ") (str/replace "\\\"" "\""))]
        (term/trace! ui "    →  " line)))))

(defn- remember [recent cell]
  (let [cells (conj recent cell)]
    (if (> (count cells) 20) (into [] (next cells)) cells)))

(defn events [ui verbose]
  (let [trace (atom (if verbose "full" "compact"))
        partial (volatile! nil)
        cells (atom [])
        cell (volatile! nil)
        reported? (volatile! false)
        finish (fn [] (when-let [flush @partial] (vreset! partial nil) (flush nil)))]
    {:trace trace :cells cells :finish! finish
     :event!
     (fn [{:keys [type code title text error? action args exit out] :as event}]
       (when-not (#{:delta :output} type) (finish))
       (let [compact? (= "compact" @trace)
             full? (= "full" @trace)]
         (case type
           :delta (do (when-not @partial
                        (term/status! ui "Writing")
                        (vreset! partial (term/stream ui)))
                      (@partial text))
           :cell (do (vreset! cell {:code code})
                     (vreset! reported? false)
                     (cond full? (do (when title (term/note! ui title)) (term/message! ui (str "  clj  " code)))
                           compact? (term/cell! ui title code)))
           :edit (do (vreset! reported? true)
                     (swap! (:activity ui) update :files (fnil conj #{}) (:path event))
                     (when (or compact? full?) (term/change! ui event)))
           :command (let [label (str/join " " args)]
                      (term/status! ui (str "Running " (first args)))
                      (when (and compact? (not (str/starts-with? (str (:code @cell)) "(project/run ")))
                        (term/trace! ui "  run  " label)))
           :output (when-not (= "quiet" @trace) (term/progress! ui text))
           :exit (do (vreset! reported? true)
                     (when compact?
                       (let [lines (remove str/blank? (str/split-lines out))
                             sample (if (zero? exit) (take-last 2 lines) (take 2 lines))]
                         (if (zero? exit)
                           (term/trace! ui "    ✓  " (if (seq sample) (str/join " · " sample) "exit 0") "32")
                           (term/trace! ui (str "    !  exit " exit "  ") (str/join " · " sample) "31")))))
           :result (let [{:keys [code running?]} @cell]
                     (vreset! cell nil)
                     (when-not error?
                       (when running? (swap! cells remember {:code code :result text}))
                       (cond full? (term/message! ui (str "    →  " text))
                             (and compact? (or (not @reported?) (str/starts-with? text "Error:")))
                             (preview-result ui text))))
           :host (term/status! ui (cond (:outside-sandbox action) "Host command"
                                        (:mcp action) "MCP" (:GET action) "Fetching" :else "Working"))
           :notice (term/note! ui text)
           :status (do
                     ;; Only model evaluations have a preceding proposal.
                     (when (and (= text "Evaluating") @cell (not (:running? @cell)))
                       (vswap! cell assoc :running? true)
                       (swap! (:activity ui) update :cells inc))
                     (term/status! ui text)))))}))

(defrecord Task [label steer? f]
  Runnable
  (run [_] (f)))

(defn- follow-ups [queue]
  ;; Only consume ordinary prompts before the next explicitly queued task.
  ;; If the model is already finishing, the executor runs them as new turns.
  (loop [parts []]
    (let [item (.peek ^LinkedBlockingQueue queue)]
      (if (and (:steer? item) (.remove ^LinkedBlockingQueue queue item))
        (recur (conj parts (:label item)))
        (when (seq parts) (str/join "\n\n" parts))))))

(defn begin [ui pending {:keys [verbose trace]}]
  (let [queue (LinkedBlockingQueue.)
        executor (ThreadPoolExecutor. 1 1 0 TimeUnit/SECONDS queue (.factory (Thread/ofVirtual)))
        ticker (Thread/startVirtualThread
                (fn []
                  (try (while (not (.isShutdown executor))
                         (Thread/sleep 1000)
                         (when-let [activity @(:activity ui)]
                           (when-not (:paused activity) (term/refresh! ui))))
                       (catch InterruptedException _))))
        client (events ui verbose)]
    (when trace (reset! (:trace client) trace))
    (assoc client :ui ui :runner executor :ticker ticker :active (atom {:generation 0})
           :inspection (atom nil)
           :pending pending :approve (partial ask! ui pending queue)
           :steer! #(follow-ups queue))))

(defn queue [{:keys [^ThreadPoolExecutor runner]}]
  (.getQueue runner))

(defn busy? [{:keys [^ThreadPoolExecutor runner]}]
  (or (pos? (.getActiveCount runner)) (not (.isEmpty (.getQueue runner)))))

(defn inspect! [{:keys [ui inspection]} f]
  ;; Read-only views never queue behind a long model turn or consume its replies.
  (when-let [pending @inspection] (future-cancel pending))
  (reset! inspection (future (try (f)
                                  (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))))
  nil)

(defn stop! [{:keys [^ThreadPoolExecutor runner active inspection current]}]
  (when-let [pending @inspection] (future-cancel pending))
  (locking active
    ;; The executor may already have taken a task which hasn't yet registered
    ;; its thread. Invalidate those tasks as well as clearing the pending queue.
    (swap! active update :generation inc)
    (.clear (.getQueue runner))
    (when-let [^Thread thread (:thread @active)] (.interrupt thread))
    (when-let [cancel! (some-> current deref :cancel-reviews!)] (cancel!))))

(defn close! [{:keys [^ThreadPoolExecutor runner ^Thread ticker] :as app}]
  (.interrupt ticker)
  (stop! app)
  (.shutdown runner)
  (.awaitTermination runner 5 TimeUnit/SECONDS))

(defn- report! [{:keys [started cells files]} ui]
  (when (pos? cells)
    (term/note! ui (str "  " (term/elapsed started) " · " cells (if (= 1 cells) " cell" " cells")
                        (when (seq files) (str " · " (count files) (if (= 1 (count files)) " file" " files")))))))

(defn- run-job! [{:keys [ui runner active finish! trace] :as app} generation f]
  (when (locking active
          (when (= generation (:generation @active))
            (swap! active assoc :thread (Thread/currentThread))))
    (term/begin! ui (queue app))
    (try
      (f)
      (catch InterruptedException _
        (finish!) (term/note! ui "Stopped."))
      (catch clojure.lang.ExceptionInfo e
        (finish!)
        (when (:declined (ex-data e)) (.clear (.getQueue ^ThreadPoolExecutor runner)))
        (term/error! ui (ex-message e)))
      (finally
        (locking active (swap! active dissoc :thread))
        (finish!)
        (when-not (= "quiet" @trace) (report! @(:activity ui) ui))
        (term/finish! ui)))))

(defn enqueue! [{:keys [ui ^ThreadPoolExecutor runner active] :as app} label steer? f]
  (let [generation (:generation @active)]
    (.execute runner (->Task label steer? (bound-fn [] (run-job! app generation f))))
    (when (and steer? @(:pending app)) (redirect! (:pending app) (queue app)))
    (term/refresh! ui)))
