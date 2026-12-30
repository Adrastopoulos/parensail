(ns parensail.protocol.link
  "One pipe pair between the core and the live image. Either side can call the
  other while it waits for an answer, and cancel a call that it started.
  Messages are EDN data. Reading one never evaluates code."
  (:require [clojure.edn :as edn])
  (:import [java.io DataInputStream DataOutputStream InputStream OutputStream]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent CompletableFuture ConcurrentHashMap ExecutionException
            LinkedBlockingQueue TimeUnit TimeoutException]
           [java.util.concurrent.atomic AtomicLong]))

(def ^:private frame-limit (* 16 1024 1024))
(def ^:private backlog-limit 20000)
(def ^:private settle-ms 5000)

(defn- encode ^bytes [message]
  (binding [*print-length* nil *print-level* nil *print-meta* false *print-dup* false
            *print-readably* true *print-namespace-maps* false]
    (let [buf (.getBytes (pr-str message) StandardCharsets/UTF_8)]
      (when (> (alength buf) frame-limit)
        (throw (ex-info "Message exceeds the 16 MiB limit." {})))
      buf)))

(defn- receive! [^DataInputStream in]
  (let [size (.readInt in)]
    (when-not (<= 1 size frame-limit) (throw (ex-info "Invalid message size." {})))
    (let [buf (byte-array size)]
      (.readFully in buf)
      (edn/read-string (String. buf StandardCharsets/UTF_8)))))

(defn- plain-data
  "Error data can hold a cause, a thread or a client. Only simple flags cross."
  [data]
  (into {} (filter (fn [[k v]] (and (keyword? k) (or (boolean? v) (keyword? v) (string? v) (int? v))))) data))

(defn- failure [id ^Throwable e]
  (cond
    (instance? InterruptedException e) [:error id "Stopped." {:interrupted true}]
    (instance? clojure.lang.ExceptionInfo e) [:error id (or (ex-message e) "Failed.") (plain-data (ex-data e))]
    :else [:error id (str (.getSimpleName (class e)) (when-let [text (ex-message e)] (str ": " text)))
           {:defect true}]))

(defn- send! [{:keys [^LinkedBlockingQueue outgoing closed]} message]
  ;; Encode on the caller, so a value that cannot cross fails where it was made.
  (let [frame (encode message)]
    (when (realized? closed) (throw (ex-info "The live process has stopped." {:closed true})))
    (.offer outgoing frame)))

(defn- shut! [{:keys [closed ^ConcurrentHashMap waiting ^ConcurrentHashMap running ^LinkedBlockingQueue outgoing
                      ^LinkedBlockingQueue incoming ^InputStream in ^OutputStream out on-close]} reason]
  (when (deliver closed reason)
    (doseq [^CompletableFuture pending (vec (.values waiting))]
      (.completeExceptionally pending (ex-info "The live process has stopped." {:closed true})))
    ;; A call from the other side can be what closes this link. It must finish.
    (doseq [^Thread thread (vec (.values running))]
      (when-not (identical? thread (Thread/currentThread)) (.interrupt thread)))
    ;; Unlike put, offer also works on a thread that was interrupted.
    (.offer outgoing ::end)
    (.offer incoming ::end)
    (try (.close out) (catch Exception _))
    (try (.close in) (catch Exception _))
    (when on-close (on-close reason))))

(defn- answer! [{:keys [calls ^ConcurrentHashMap running platform-threads?] :as link} id op args]
  (let [run (fn []
              (let [reply (try
                            ;; A process that was replaced may not start more work.
                            (when (realized? (:closed link)) (throw (ex-info "The live process has stopped." {:closed true})))
                            (if-let [f (calls op)]
                              [:ok id (apply f args)]
                              (throw (ex-info (str "Unavailable operation: " op) {})))
                            (catch Throwable e (failure id e)))]
                (.remove running id)
                ;; A cancelled call still sends its reply.
                (Thread/interrupted)
                (try (send! link reply)
                     (catch clojure.lang.ExceptionInfo e
                       (when-not (:closed (ex-data e)) (send! link (failure id e)))))))
        task (bound-fn [] (try (run) (catch clojure.lang.ExceptionInfo _)))
        ^Thread thread (if platform-threads?
                         (doto (Thread. ^Runnable task) (.setDaemon true))
                         (.unstarted (Thread/ofVirtual) ^Runnable task))]
    ;; The reader registers each call before it can read that call's cancellation.
    (.put running id thread)
    (.start thread)))

(defn- dispatch! [{:keys [^ConcurrentHashMap waiting ^ConcurrentHashMap running ^LinkedBlockingQueue incoming
                          updates] :as link}
                  [kind id & more]]
  (case kind
    :call (answer! link id (first more) (second more))
    ;; An update is applied here, so state that the other side sent before a
    ;; reply is also visible before that reply.
    :tell (if-let [f (when updates (updates id))]
            (apply f (first more))
            (do (when (> (.size incoming) backlog-limit) (throw (ex-info "Too many unread messages." {})))
                (.put incoming [id (first more)])))
    :cancel (when-let [^Thread thread (.get running id)] (.interrupt thread))
    :ok (when-let [^CompletableFuture pending (.remove waiting id)] (.complete pending (first more)))
    :error (when-let [^CompletableFuture pending (.remove waiting id)]
             (.completeExceptionally pending (ex-info (first more) (or (second more) {}))))))

(defn- daemon [name f]
  (doto (Thread. ^Runnable f ^String name) (.setDaemon true) .start))

(defn call!
  "Runs op on the other side and returns its value. Interrupt the calling thread
  to cancel. The call then waits for the other side to finish its own cleanup."
  [{:keys [^ConcurrentHashMap waiting ^AtomicLong ids] :as link} op & args]
  (let [id (.incrementAndGet ids)
        pending (CompletableFuture.)]
    (.put waiting id pending)
    (try
      (send! link [:call id op (vec args)])
      ;; The link can close between the send and this wait.
      (when (realized? (:closed link))
        (.completeExceptionally pending (ex-info "The live process has stopped." {:closed true})))
      (.get pending)
      (catch InterruptedException e
        (try (send! link [:cancel id])
             (.get pending settle-ms TimeUnit/MILLISECONDS)
             (catch ExecutionException _)
             (catch TimeoutException _)
             (catch clojure.lang.ExceptionInfo _))
        (throw e))
      (catch ExecutionException e
        (let [cause (ex-cause e)]
          (throw (if (:interrupted (ex-data cause)) (InterruptedException.) cause))))
      (finally (.remove waiting id)))))

(defn tell!
  "Sends a one-way message. The other side handles these one at a time, in order.
  Returns false after the link has closed."
  [link op & args]
  (try (send! link [:tell op (vec args)])
       true
       (catch clojure.lang.ExceptionInfo e
         (if (:closed (ex-data e)) false (throw e)))))

(defn settle!
  "Waits until this side has handled every one-way message that it has received."
  [{:keys [^LinkedBlockingQueue incoming closed]}]
  (let [done (promise)]
    (.put incoming done)
    (loop []
      (when-not (or (deref done 50 false) (realized? closed)) (recur)))))

(defn open
  "Starts a link. calls maps an operation name to a function, which can block and
  can use the link. tells maps a name to a function for a one-way message, one at
  a time. updates does the same for state, before any later reply arrives, so its
  functions must only store a value. Each of the three can also be a function of the
  name. on-close receives the reason once: nil at end of input, else the exception.
  Calls run on virtual threads, or on platform threads, whose computing time Java
  can tell."
  [^InputStream in ^OutputStream out {:keys [calls tells updates on-close platform-threads?]}]
  (let [link {:in in :out out :calls calls :updates updates :on-close on-close :closed (promise)
              :platform-threads? platform-threads?
              :outgoing (LinkedBlockingQueue.) :incoming (LinkedBlockingQueue.)
              :waiting (ConcurrentHashMap.) :running (ConcurrentHashMap.) :ids (AtomicLong.)}
        data-in (DataInputStream. in)
        data-out (DataOutputStream. out)]
    ;; One writer thread keeps the order, and an interrupted caller cannot
    ;; leave half a message on the pipe.
    (daemon "link-writer"
            #(try (loop []
                    (let [frame (.take ^LinkedBlockingQueue (:outgoing link))]
                      (when-not (= ::end frame)
                        (.writeInt data-out (alength ^bytes frame))
                        (.write data-out ^bytes frame)
                        (when (.isEmpty ^LinkedBlockingQueue (:outgoing link)) (.flush data-out))
                        (recur))))
                  (catch Exception e (shut! link e))))
    (daemon "link-events"
            #(try (loop []
                    (let [item (.take ^LinkedBlockingQueue (:incoming link))]
                      (when-not (= ::end item)
                        (if (vector? item)
                          (when-let [f (when tells (tells (first item)))] (apply f (second item)))
                          (deliver item true))
                        (recur))))
                  (catch Throwable e (shut! link e))))
    (daemon "link-reader"
            #(try (loop [] (dispatch! link (receive! data-in)) (recur))
                  (catch java.io.EOFException _ (shut! link nil))
                  (catch Throwable e (shut! link e))))
    link))

(defn close! [link]
  (shut! link nil))

(defn closed? [link]
  (realized? (:closed link)))
