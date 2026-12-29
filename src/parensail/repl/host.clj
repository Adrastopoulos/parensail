(ns parensail.repl.host
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.workspace.home :as home]
            [parensail.workspace.process :as process]
            [parensail.repl.wire :as wire]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io ByteArrayOutputStream Closeable DataInputStream DataOutputStream IOException]
           [java.util Base64]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(defn- end! [lanes]
  (doseq [^LinkedBlockingQueue lane (vals lanes)]
    (when-not (.offer lane ::closed)
      (.clear lane)
      (.offer lane ::closed))))

(defn- route!
  "Gives each message to the evaluation that it belongs to. A full lane makes the
  worker wait, so untrusted code cannot fill the memory of this process."
  ^Thread [output lanes]
  (Thread/startVirtualThread
   (fn []
     (try
       (loop []
         (let [[id op payload :as message] (wire/receive! output)]
           (when-not (and (= 3 (count message)) (contains? lanes id) (string? op))
             (throw (ex-info "Malformed REPL message." {})))
           (.put ^LinkedBlockingQueue (lanes id) [op payload])
           (recur)))
       (catch InterruptedException _)
       (catch Throwable _ (end! lanes))))))

(defrecord Worker [^Process process ^DataOutputStream input ^DataInputStream output lanes ^Thread router
                   operations event! image! scratch offered]
  Closeable
  (close [_]
    (try
      (process/terminate! process)
      (.interrupt router)
      ;; The other lane can still wait for a reply.
      (end! lanes)
      (.close input)
      (.close output)
      (finally (when scratch (process/clean! scratch))))))

(defn start [dir {:keys [operations read-only?] :as options}]
  (let [dir (sandbox/workspace dir)
        scratch (when-not read-only? (process/scratch!))
        access (-> (select-keys options [:read-paths :read-only? :executables :home :dirs])
                   (assoc :git (some-> (:git options) deref)))
        proc (try (when scratch (home/link! (:home access) scratch))
                  (process/launch! #(sandbox/launch dir (assoc access :worker-scratch scratch)))
                  (catch Exception e (when scratch (process/clean! scratch)) (throw e)))
        input (DataOutputStream. (.getOutputStream proc))
        output (DataInputStream. (.getInputStream proc))
        lanes {"agent" (LinkedBlockingQueue. 16) "person" (LinkedBlockingQueue. 16)}
        worker (->Worker proc input output lanes (route! output lanes) operations (:event! options) (:image! options) scratch (atom nil))]
    (try
      (wire/send! input (update-vals (or operations {}) :usage))
      worker
      (catch Exception e (.close worker) (throw e)))))

(defn- receive [{:keys [lanes]} lane]
  (let [message (.poll ^LinkedBlockingQueue (lanes lane) 120 TimeUnit/SECONDS)]
    (case message
      nil (throw (ex-info "REPL timed out. Restarting without previous bindings." {:reset-worker true}))
      ::closed (throw (ex-info "REPL process exited. Restarting without previous bindings." {:reset-worker true}))
      message)))

(defn- send! [{:keys [input]} lane tag payload]
  (locking input (wire/send! input [lane tag payload])))

(defn- respond [{:keys [operations offered] :as worker} lane op args]
  (let [{:keys [invoke usage]} (or (get operations op) (get @offered op))]
    (try
      (when-not (and invoke (vector? args))
        (throw (ex-info "Unavailable host operation." {})))
      (send! worker lane "ok" (apply invoke args))
      (catch clojure.lang.ExceptionInfo e
        (send! worker lane "error" (ex-message e)))
      (catch clojure.lang.ArityException _
        (send! worker lane "error" (str "Usage: " usage)))
      ;; The worker waits for exactly one reply. Without it, the next cell is
      ;; read as the answer to this call.
      (catch RuntimeException e
        (send! worker lane "error" (str op " failed: " (or (ex-message e) (.getSimpleName (class e)))))))))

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
  [{:keys [image!] :as worker} lane ^ByteArrayOutputStream parts {:strs [^String data last?]}]
  ;; The worker is untrusted, so bound what it can make this process hold.
  (when (> (+ (.size parts) (count data)) (* 2 image-limit))
    (throw (ex-info "The REPL sent too much image data." {:reset-worker true})))
  (try (.writeBytes parts (.decode (Base64/getDecoder) data))
       (catch RuntimeException e (throw (ex-info "Malformed REPL image." {:reset-worker true} e))))
  (when last?
    (let [bytes (.toByteArray parts)
          _ (.reset parts)
          [tag value] (try
                        (when-not image! (throw (ex-info "Images cannot be attached here." {})))
                        ["ok" (attachment/placeholder (image! bytes))]
                        (catch clojure.lang.ExceptionInfo e ["error" (ex-message e)]))]
      (send! worker lane tag value))))

(defn- show-edit! [{:keys [event!]} payload]
  (when (and event! (map? payload))
    (when-let [edit (edit-event payload)] (event! edit))))

(defn- failure
  "A form that threw: :content is what the model reads. :failed has the :cause, and
  the :exit of a command that ended the form, whose output is then the cause."
  [{:strs [printed problem cause exit]}]
  (when-not (and (every? string? [printed problem cause]) (or (nil? exit) (int? exit)))
    (throw (ex-info "Malformed REPL result." {})))
  {:content (str printed (when-not (or (= "" printed) (str/ends-with? printed "\n")) "\n") problem)
   :printed printed :problem problem
   :failed (cond-> {:cause cause} exit (assoc :exit exit))})

(defn- raise [{:keys [content]}]
  (throw (ex-info content {})))

(defn- exchange [worker lane kind code on-error]
  (send! worker lane kind code)
  (loop [parts (ByteArrayOutputStream.)]
    (let [[op payload] (receive worker lane)]
      (case op
        "result" (if (string? payload) payload (throw (ex-info "Malformed REPL result." {})))
        "view" (let [[view value printed :as parts] (when (vector? payload) payload)]
                 (when-not (and (= 3 (count parts)) (contains? @(:offered worker) view) (string? printed))
                   (throw (ex-info "Malformed REPL result." {})))
                 {:view view :value value :printed printed})
        "error" (on-error (failure (when (map? payload) payload)))
        "edit" (do (show-edit! worker payload) (recur parts))
        "image" (do (receive-image! worker lane parts payload) (recur parts))
        (do (respond worker lane op payload) (recur parts))))))

(def ^:private stop-limit-ms 2000)

(defn stop!
  "Ends the form that a lane runs, and every process that the REPL started. The
  definitions stay. Returns false when something goes on, for example a loop that
  never waits or a future. Only closing the worker ends that."
  [{:keys [process lanes] :as worker} lane]
  (try
    (send! worker lane "stop" nil)
    (let [end (+ (System/nanoTime) (* stop-limit-ms 1000000))]
      (loop []
        (let [message (.poll ^LinkedBlockingQueue (lanes lane) (- end (System/nanoTime)) TimeUnit/NANOSECONDS)
              [op payload] (when (vector? message) message)]
          (case op
            nil false
            ;; The form is interrupted, so it cannot take the end of a command for
            ;; its result and go on. The sandbox does not let the worker do this.
            "stopping" (do (process/end-children! process) (recur))
            ;; Once more, for a command that the form was just starting.
            "stopped" (do (process/end-children! process) (true? payload))
            "edit" (do (show-edit! worker payload) (recur))
            ;; The rest belongs to the form that ended.
            (recur)))))
    (catch IOException _ false)
    (catch InterruptedException _ false)))

(defn offer!
  "Adds functions to those that the worker started with. The interface can gain
  some while the worker runs, so this sends what the worker does not have yet."
  [{:keys [offered] :as worker} lane functions]
  (when-not (identical? functions @offered)
    (let [known (update-vals @offered :usage)
          added (into {} (remove (fn [[op usage]] (= usage (known op)))) (update-vals functions :usage))]
      (when (seq added) (exchange worker lane "install" added raise))
      (reset! offered functions))))

(defn adopt!
  "Gives a running worker the operations of an updated application. Its
  definitions stay. Returns the worker to use from now on."
  [worker operations]
  (let [usages #(update-vals (or % {}) :usage)
        known (usages (:operations worker))
        added (into {} (remove (fn [[op usage]] (= usage (known op)))) (usages operations))]
    (when (seq added) (exchange worker "agent" "extend" added raise))
    (assoc worker :operations operations)))

(defn evaluate
  "Runs code for the \"agent\" or the \"person\". Each can run one form at a time,
  beside the other. Returns the printed text. If the person's form ends with the
  data of an offered function, returns that as :view, :value and :printed. If the
  form throws, returns :content, :printed, :problem and :failed."
  ([worker code] (evaluate worker "agent" code))
  ([worker lane code] (exchange worker lane "eval" code identity)))

(defn text
  "A result of evaluate as text, or nil for the data of an offered function."
  [result]
  (if (string? result) result (:content result)))

(defn run! [worker kind code]
  (exchange worker "agent" kind code raise))
