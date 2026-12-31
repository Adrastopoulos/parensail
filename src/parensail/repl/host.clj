(ns parensail.repl.host
  "The application's side of a REPL process. Forms run beside each other, each in
  a lane of its own, and share every definition. A form can take any time: only
  the end of the process, or a stop, ends one that has not finished."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.workspace.home :as home]
            [parensail.workspace.output :as output]
            [parensail.workspace.process :as process]
            [parensail.repl.wire :as wire]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io ByteArrayOutputStream Closeable DataInputStream DataOutputStream IOException]
           [java.util Base64 Set]
           [java.util.concurrent ConcurrentHashMap LinkedBlockingQueue TimeUnit]))

(defn- gone []
  (ex-info "The REPL process ended. The next cell starts a new one, without the earlier definitions. File changes remain."
           {:reset-worker true}))

(defn- end! [{:keys [ended ^ConcurrentHashMap lanes]}]
  (deliver ended true)
  (doseq [^LinkedBlockingQueue lane (.values lanes)]
    (when-not (.offer lane ::closed)
      (.clear lane)
      (.offer lane ::closed))))

(defn- route!
  "Gives each message to the evaluation that it belongs to. A full lane makes the
  worker wait, so untrusted code cannot fill the memory of this process."
  ^Thread [output {:keys [^ConcurrentHashMap lanes] :as ends}]
  (Thread/startVirtualThread
   (fn []
     (try
       (loop []
         (let [[id op payload :as message] (wire/receive! output)]
           (when-not (and (= 3 (count message)) (string? id) (string? op))
             (throw (ex-info "Malformed REPL message." {})))
           ;; A form that did not react to its stop has no lane any more.
           (when-let [lane (.get lanes id)] (.put ^LinkedBlockingQueue lane [op payload]))
           (recur)))
       (catch InterruptedException _)
       (catch Throwable _ (end! ends))))))

(defrecord Worker [^Process process ^DataOutputStream input ^DataInputStream output ends ^Thread router
                   operations event! image! scratch offered state]
  Closeable
  (close [_]
    (try
      (process/terminate! process)
      (.interrupt router)
      (end! ends)
      (.close input)
      (.close output)
      (catch IOException _)
      (finally (when scratch (process/clean! scratch))))))

(defn start
  "Starts a worker for a directory. :scratch is a directory for its temporary files that
  outlives it, already with the links of :home. Without one, the worker has its own."
  [dir {:keys [operations read-only? scratch] :as options}]
  (let [dir (sandbox/workspace dir)
        own (when-not (or read-only? scratch) (process/scratch!))
        access (-> (select-keys options [:read-paths :read-only? :executables :home :dirs])
                   (assoc :git (some-> (:git options) deref)))
        proc (try (when own (home/link! (:home access) own))
                  (process/launch! #(sandbox/launch dir (assoc access :worker-scratch (or own scratch))))
                  (catch Exception e (when own (process/clean! own)) (throw e)))
        input (DataOutputStream. (.getOutputStream proc))
        output (DataInputStream. (.getInputStream proc))
        ends {:lanes (ConcurrentHashMap.) :ended (promise)}
        worker (->Worker proc input output ends (route! output ends) operations (:event! options) (:image! options) own (atom nil)
                         (atom {:idle (sorted-set) :lanes 0 :running 0}))]
    (try
      (wire/send! input (update-vals (or operations {}) :usage))
      worker
      (catch Exception e (.close worker) (throw e)))))

(defn usable?
  "Whether this process still runs and speaks the language of this release."
  [{:keys [ends state]}]
  (boolean (and state (not (realized? (:ended ends))))))

(defn retire!
  "Closes a worker when the last form in it has ended."
  [{:keys [state] :as worker}]
  (when (zero? (:running (swap! state assoc :retired? true))) (.close ^Closeable worker)))

(defn- claim-lane!
  "A lane that no form uses. kind is \"agent\" or \"person\"."
  [{:keys [state ends]} kind]
  (let [free (fn [{:keys [idle]}] (first (filter #(str/starts-with? % kind) idle)))
        [before after] (swap-vals! state (fn [now]
                                           (let [now (update now :running inc)]
                                             (if-let [lane (free now)] (update now :idle disj lane) (update now :lanes inc)))))
        lane (or (free before) (str kind "-" (:lanes after)))]
    (.put ^ConcurrentHashMap (:lanes ends) lane (LinkedBlockingQueue. 16))
    lane))

(defn- leave-lane! [{:keys [state ends] :as worker} lane reusable?]
  (.remove ^ConcurrentHashMap (:lanes ends) lane)
  (let [{:keys [running retired?]} (swap! state #(cond-> (update % :running dec) reusable? (update :idle conj lane)))]
    (when (and retired? (zero? running)) (.close ^Closeable worker))))

(defn- receive [{:keys [ends]} lane]
  (let [^LinkedBlockingQueue queue (.get ^ConcurrentHashMap (:lanes ends) lane)]
    ;; The process can end between the last message and this one.
    (when (and (.isEmpty queue) (realized? (:ended ends))) (throw (gone)))
    (let [message (.take queue)]
      (if (= ::closed message) (throw (gone)) message))))

(defn- send! [{:keys [input]} lane tag payload]
  (try (locking input (wire/send! input [lane tag payload]))
       (catch IOException _ (throw (gone)))))

(def ^:private call-limit "Requests that one form can have open. pmap needs about as many as there are cores." 64)

(def ^:dynamic *go-on!*
  "Throws if the form ended while a host request waited for its turn."
  (constantly nil))

(defn- outcome
  "The answer to a request. For a wrong argument it has the usage, and a call that is right."
  [{:keys [operations offered]} op args]
  (let [{:keys [invoke usage example]} (or (get operations op) (get @offered op))
        right (str "Usage: " usage (when example (str "\nExample: " example)))]
    (try
      (when-not (and invoke (vector? args))
        (throw (ex-info (str (pr-str op) " does not exist here, or not any more. (help) lists the functions.") {})))
      ["ok" (apply invoke args)]
      (catch clojure.lang.ExceptionInfo e ["error" (cond-> (ex-message e) (:argument (ex-data e)) (str "\n" right))])
      (catch clojure.lang.ArityException _ ["error" right])
      (catch InterruptedException _ ["error" "Stopped."])
      ;; A value of another type than the function expects.
      (catch ClassCastException _ ["error" (str op " got a value of the wrong type.\n" right)])
      (catch Throwable e ["error" (str op " failed: " (or (ex-message e) (.getSimpleName (class e))))]))))

(defn- reply!
  "The worker waits for exactly one reply to each request."
  [worker lane id [status value]]
  (try (send! worker lane "answer" {:id id :status status :value value})
       (catch clojure.lang.ExceptionInfo e
         (when-not (:reset-worker (ex-data e))
           (send! worker lane "answer" {:id id :status "error" :value (ex-message e)})))))

(defn- respond!
  "Serves one request on a thread of its own, because a form can have several."
  [worker lane ^Set calls {:strs [id op args]}]
  (if (>= (.size calls) call-limit)
    (reply! worker lane id ["error" (str "A form can have up to " call-limit " host requests at a time.")])
    (let [work (bound-fn []
                 (try (reply! worker lane id (outcome worker op args))
                      (catch clojure.lang.ExceptionInfo _)
                      (finally (.remove calls (Thread/currentThread)))))
          thread (.unstarted (Thread/ofVirtual) ^Runnable work)]
      (.add calls thread)
      (.start thread))))

(defn- preview [{:strs [line before after removed added old-line]}]
  (when (and (pos-int? line) (nat-int? removed) (nat-int? added)
             (vector? before) (vector? after) (every? string? (concat before after)))
    (cond-> {:line line :removed removed :added added :before before :after after}
      (pos-int? old-line) (assoc :old-line old-line))))

(defn- edit-event [{:strs [path hunks] :as payload}]
  (when (string? path)
    (when-let [first-hunk (preview payload)]
      (let [parts (when (vector? hunks) (mapv preview (take 4 hunks)))]
        (cond-> (assoc first-hunk :type :edit :path path)
          (and (seq parts) (every? some? parts)) (assoc :hunks parts))))))

(def ^:private image-limit (* 32 1024 1024))

(defn- receive-image!
  "Collects the parts of one image. Answers the worker after the last one."
  [{:keys [image!] :as worker} lane images {:strs [id ^String data last?]}]
  (let [^ByteArrayOutputStream parts (or (get @images id) (ByteArrayOutputStream.))]
    ;; The worker is untrusted, so bound what it can make this process hold.
    (when (> (+ (transduce (map #(.size ^ByteArrayOutputStream %)) + (vals @images)) (count data)) (* 2 image-limit))
      (throw (ex-info "The REPL sent too much image data." {:reset-worker true})))
    (try (.writeBytes parts (.decode (Base64/getDecoder) data))
         (catch RuntimeException e (throw (ex-info "Malformed REPL image." {:reset-worker true} e))))
    (if last?
      (do (vswap! images dissoc id)
          (reply! worker lane id
                  (try
                    (when-not image! (throw (ex-info "Images cannot be attached here." {})))
                    ["ok" (attachment/placeholder (image! (.toByteArray parts)))]
                    (catch clojure.lang.ExceptionInfo e ["error" (ex-message e)]))))
      (vswap! images assoc id parts))))

(defn- show-edit! [{:keys [event!]} payload]
  (when (and event! (map? payload))
    (when-let [edit (edit-event payload)] (event! edit))))

(def shown-limit "The bytes of output that the result of a form has." 16384)

(defn- failure
  "A form that threw: :content is what the model reads. :failed has the :cause, and
  the :exit of a command that ended the form, whose output is then the cause."
  [printed {:strs [problem cause exit]}]
  (when-not (and (every? string? [problem cause]) (or (nil? exit) (int? exit)))
    (throw (ex-info "Malformed REPL result." {:reset-worker true})))
  {:content (str printed (when-not (or (= "" printed) (str/ends-with? printed "\n")) "\n") problem)
   :printed printed :problem problem
   :failed (cond-> {:cause cause} exit (assoc :exit exit))})

(defn- raise [{:keys [content]}]
  (throw (ex-info content {})))

(def ^:private stop-limit-ms "How long a form has to react to its stop." 2000)
(def ^:private answer-limit-ms
  "How long the process can take to say which commands belong to other forms. Until it
  does, nothing can be ended. Its answer needs no other work, so one that never comes
  means that the process hangs."
  30000)

(defn- stop!
  "Ends the form that a lane runs, with the commands that it started. Definitions
  and other forms stay. Returns false if the form goes on, for example in a loop
  that never waits. Only the end of the process ends that."
  [{:keys [process ends] :as worker} lane]
  (try
    (send! worker lane "stop" nil)
    (let [^LinkedBlockingQueue queue (.get ^ConcurrentHashMap (:lanes ends) lane)
          after #(+ (System/nanoTime) (* 1000000 (long %)))
          ;; The form is interrupted, so it cannot take the end of a command for
          ;; its result and go on. The sandbox does not let the worker do this.
          end-commands! #(process/end-children! process (set %))]
      (loop [end (after answer-limit-ms)]
        (let [message (.poll queue (- end (System/nanoTime)) TimeUnit/NANOSECONDS)
              [op payload] (when (vector? message) message)]
          (case op
            nil false
            "stopping" (do (end-commands! payload) (recur (after stop-limit-ms)))
            ;; Once more, for a command that the form was just starting.
            "stopped" (do (end-commands! payload) true)
            "edit" (do (show-edit! worker payload) (recur end))
            ;; The rest belongs to the form that ended.
            (recur end)))))
    (catch clojure.lang.ExceptionInfo _ true)
    (catch InterruptedException _ false)))

(defn- tell-unhandled!
  "The form ended, but a command in it failed and nothing in the form dealt with that."
  [{:keys [event!]} {:strs [exit cause]}]
  (when (and event! (int? exit) (string? cause))
    (event! {:type :unhandled :exit exit :cause cause})))

(defn- await-result [worker lane log on-error calls]
  (let [images (volatile! {})
        printed #(output/excerpt log shown-limit)]
    (loop []
      (let [[op payload] (receive worker lane)]
        (case op
          "print" (do (output/append-text! log (str payload)) (recur))
          "result" (if (string? payload) payload (printed))
          "view" (let [[view value :as parts] (when (vector? payload) payload)]
                   (when-not (and (= 2 (count parts)) (contains? @(:offered worker) view))
                     (throw (ex-info "Malformed REPL result." {:reset-worker true})))
                   {:view view :value value :printed (printed)})
          "error" (let [{:keys [problem] :as failed} (failure (printed) (when (map? payload) payload))]
                    (output/append-text! log (str "\n" problem))
                    (on-error failed))
          "edit" (do (show-edit! worker payload) (recur))
          "unhandled" (do (tell-unhandled! worker payload) (recur))
          "image" (do (receive-image! worker lane images payload) (recur))
          "call" (do (respond! worker lane calls payload) (recur))
          (throw (ex-info "Malformed REPL message." {:reset-worker true})))))))

(defn- exchange [worker lane-kind kind code log on-error]
  (let [lane (claim-lane! worker lane-kind)
        calls (ConcurrentHashMap/newKeySet)
        ended? (volatile! false)
        reusable? (volatile! true)]
    (try
      (send! worker lane kind code)
      (binding [*go-on!* #(when @ended? (throw (InterruptedException.)))]
        (try (await-result worker lane log on-error calls)
             ;; Interrupting one request can wake another before its own interrupt.
             (finally (vreset! ended? true))))
      (catch InterruptedException e
        (doseq [^Thread call calls] (.interrupt call))
        (vreset! reusable? (stop! worker lane))
        (throw (if @reusable? e (ex-info "The form does not react to its stop and still runs." {:runs-on true} e))))
      (finally
        (doseq [^Thread call calls] (.interrupt call))
        (leave-lane! worker lane @reusable?)))))

(defn- add-functions! [worker kind known functions]
  (let [added (into {} (remove (fn [[op usage]] (= usage (known op)))) (update-vals functions :usage))]
    (when (seq added) (exchange worker "agent" kind added (output/open) raise))))

(defn offer!
  "Adds functions to those that the worker started with. The interface can gain
  some while the worker runs, so this sends what the worker does not have yet."
  [{:keys [offered] :as worker} functions]
  (when-not (identical? functions @offered)
    (add-functions! worker "install" (update-vals (or @offered {}) :usage) functions)
    (reset! offered functions)))

(defn adopt!
  "Gives a running worker the operations of an updated application. Its
  definitions stay. Returns the worker to use from now on."
  [worker operations]
  (add-functions! worker "extend" (update-vals (or (:operations worker) {}) :usage) (or operations {}))
  (assoc worker :operations operations))

(defn evaluate
  "Runs code for the \"agent\" or the \"person\" and waits for its end. Returns the
  printed text. If the person's form ends with the data of an offered function,
  returns that as :view, :value and :printed. If the form throws, returns
  :content, :printed, :problem and :failed. An interrupt stops the form. log gets
  the whole output, of which a result has the start and the end."
  ([worker code] (evaluate worker "agent" code))
  ([worker lane code] (evaluate worker lane code (output/open)))
  ([worker lane code log] (exchange worker lane "eval" code log identity)))

(defn text
  "A result of evaluate as text, or nil for the data of an offered function."
  [result]
  (if (string? result) result (:content result)))

(defn run! [worker kind code]
  (exchange worker "agent" kind code (output/open) raise))
