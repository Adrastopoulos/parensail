(ns parensail.session.host
  "Owns one saved chat in a process without a terminal. It goes on while no client is
  connected. Clients reach it through its address, and what they send runs on one lane."
  (:require [clojure.string :as str]
            [parensail.agent.goal :as goal]
            [parensail.agent.jobs :as jobs]
            [parensail.protocol.a2a :as a2a]
            [parensail.session.core :as session]
            [parensail.session.ledger :as ledger])
  (:import [java.util.concurrent CompletableFuture Executor]
           [java.util.concurrent.locks ReentrantLock]))

(def ^:private end-limit-ms "How long the end of the chat waits for the turn that runs." (* 2 jobs/stop-limit-ms))

(defn- owned
  "The settings of a chat with this owner. It gets no right that they do not give."
  [{:keys [no-history read-only? budget peers] :as settings}]
  (when-let [reason (cond no-history "its history is off"
                          read-only? "it is read-only"
                          budget "it has a time limit"
                          (false? peers) "the settings have :peers false")]
    (throw (ex-info (str "This chat cannot run without a terminal, because " reason ". Open it in a terminal.") {})))
  (-> settings
      (dissoc :full :global-resume? :image :controls :staged :prompt :eval :message)
      (assoc :interactive? true :save? true :background? true)))

;; The lane. Its atom has the tasks :waiting, the :thread of the one that runs, the end of
;; the last stop as :stopping, and :closed?. Its monitor makes each change one step, so a
;; message is either taken by a turn, or ended by a stop, or still waiting. One thread runs
;; the tasks, and waits on the monitor for the next one.

(defn- press!
  "Tells whether a message waits, so that a long cell goes on in the background."
  [{:keys [lane chat]}]
  (jobs/press! (:background @chat) (some :text (:waiting @lane))))

(defn- redirect!
  "A message to a turn that runs ends an open request without consent, as in the terminal."
  [{:keys [lane request]}]
  (let [{:keys [thread waiting]} @lane]
    (when (and thread (some :text waiting)) (some-> @request :decision (deliver :redirect)))))

(defn- enqueue!
  "Adds a task: the :text of the person, or :work with the session. Returns whether the
  chat still takes it."
  [{:keys [lane] :as host} {:keys [text] :as task}]
  (locking lane
    (when-not (:closed? @lane)
      (swap! lane update :waiting conj task)
      (when text (press! host) (redirect! host))
      (.notifyAll ^Object lane)
      true)))

(defn- turn!
  "Runs a turn. Its end makes the next one for a goal due, unless run! returns false."
  [{:keys [goals]} run!]
  (try (when-not (false? (run!)) (goal/turn-ended! goals nil))
       (catch Throwable e (goal/turn-ended! goals e) (throw e))))

(defn- event!
  "Shows an event to the clients, and takes up the work that it tells of."
  [{:keys [post] :as host} {:keys [type wake?] :as event}]
  (when-let [work (case type
                    :peer-message #(session/receive! % (constantly false))
                    :job-ready (when wake? (fn [session] (turn! session #(session/wake! session))))
                    :goal (fn [session] (turn! session #(boolean (session/pursue! session))))
                    nil)]
    (enqueue! host {:work work}))
  (a2a/changed! @post event)
  nil)

(defn- take!
  "Waits for the next task, that of the person first, and makes this thread its runner.
  Returns nil when the lane is closed. A stop that has not ended yet could end what starts
  now, so it comes first."
  [{:keys [lane] :as host}]
  (locking lane
    (loop []
      (let [{:keys [waiting stopping closed?]} @lane
            task (when (realized? stopping) (or (first (filter :text waiting)) (first waiting)))]
        (cond closed? nil
              task (do (swap! lane assoc :thread (Thread/currentThread) :waiting (filterv #(not (identical? task %)) waiting))
                       (press! host)
                       task)
              :else (do (.wait ^Object lane) (recur)))))))

(defn- prompt! [{:keys [post chat]} text]
  (let [session @chat]
    (a2a/person! @post)
    (turn! session #((:prompt! session) text))))

(defn- run-task! [{:keys [lane chat] :as host} {:keys [text work]}]
  (let [problem (try (if text (prompt! host text) (work @chat))
                     nil
                     (catch InterruptedException _ "Stopped.")
                     (catch Exception e (or (ex-message e) (.getSimpleName (class e))))
                     ;; A stop interrupts only the thread that it finds here, so a late one
                     ;; cannot reach the next task.
                     (finally (locking lane (swap! lane dissoc :thread) (Thread/interrupted))))]
    (when problem (event! host {:type :notice :text problem}))
    (event! host {:type :turn-ended})))

(defn- run-lane! [{:keys [finished] :as host}]
  (try
    (loop []
      (when-let [task (take! host)]
        (run-task! host task)
        (recur)))
    (catch Throwable e (deliver finished e))))

(defn- steer!
  "Takes the messages that wait, for the turn that runs."
  [{:keys [lane post chat] :as host}]
  (when-let [texts (locking lane
                     (let [{messages true others false} (group-by (comp some? :text) (:waiting @lane))]
                       (when messages
                         (swap! lane assoc :waiting (vec others))
                         (press! host)
                         (mapv :text messages))))]
    (a2a/person! @post)
    (session/attach-files @chat (str/join "\n\n" texts))))

;; Consent

(defn- ask!
  "Waits for the person's answer to this one action. Nobody else can give it: a client that
  leaves changes nothing."
  [{:keys [^ReentrantLock asking request lane] :as host} action]
  (.lockInterruptibly asking)
  (try
    (let [decision (promise)]
      (reset! request {:id (str (random-uuid)) :action action :decision decision})
      (try
        (locking lane (redirect! host))
        (event! host {:type :question})
        (case @decision
          :redirect (throw (ex-info "Not run. The user redirected the task." {:redirected true}))
          :stop (throw (InterruptedException.))
          @decision)
        (finally
          (reset! request nil)
          (event! host {:type :question}))))
    (finally (.unlock asking))))

(defn- answer!
  "Allows the open request with this ID once, or refuses it. Returns whether it was open."
  [{:keys [request]} id allow?]
  (let [{:keys [decision] open :id} @request]
    (boolean (and id (= id open) (deliver decision (true? allow?))))))

;; Actions

(defn- cancel-work! [{:keys [post chat] :as host}]
  (let [{:keys [goals] cancel! :cancel-work!} @chat]
    (doseq [step [#(a2a/cancel! @post "The user stopped the work of this chat.")
                  #(goal/pause! goals "You stopped all work.")
                  cancel!]]
      (try (step)
           (catch Exception e (event! host {:type :notice :text (str "Not all work was stopped: " (ex-message e))}))))))

(defn- stop!
  "Ends the turn, the messages that wait and the work in the background, which can take a
  moment. Later messages run after that. Other tasks stay and find nothing to do."
  [{:keys [lane request] :as host}]
  (locking lane
    (let [{:keys [^Thread thread stopping closed?]} @lane
          done (promise)]
      (when-not closed?
        (swap! lane #(assoc % :stopping done :waiting (filterv :work (:waiting %))))
        (press! host)
        ;; An answer that comes later must not allow anything.
        (some-> @request :decision (deliver :stop))
        (when thread (.interrupt thread))
        (Thread/startVirtualThread #(try @stopping (cancel-work! host)
                                         (finally (locking lane (deliver done true) (.notifyAll ^Object lane)))))
        true))))

(defn- close!
  "Ends the chat if nothing in it runs, waits or asks."
  [{:keys [lane request post chat finished]}]
  (locking lane
    (let [{:keys [thread waiting stopping closed?]} @lane
          {:keys [background goals]} @chat]
      (when-not (or closed? thread (seq waiting) (not (realized? stopping)) @request
                    (pos? (jobs/running background)) (goal/active? goals) (pos? (a2a/waiting @post)))
        (swap! lane assoc :closed? true)
        (deliver finished :closed)
        true))))

(defn- action!
  "Does what a client asks for: \"send\" with :text, which is always a message to the agent,
  \"stop\" or \"close\". Returns at once whether the chat has accepted it."
  [host op {:keys [text]}]
  (boolean (case op
             "send" (when (and (string? text) (not (str/blank? text))) (enqueue! host {:text text}))
             "stop" (stop! host)
             "close" (close! host)
             nil)))

;; Life

(defn- take-up!
  "Starts the work that an earlier process of this chat has left."
  [{:keys [post chat] :as host}]
  (let [{:keys [background goals]} @chat]
    (goal/announce-again! goals)
    (doseq [id (jobs/ready background)] (event! host {:type :job-ready :id id :wake? true}))
    (dotimes [_ (a2a/waiting @post)] (event! host {:type :peer-message}))))

(defn- end!
  "Ends the lane, then the address, then the chat, which gives its lock back."
  [{:keys [lane request post chat]} ^Thread thread]
  (try
    (locking lane
      (some-> ^Thread (:thread @lane) .interrupt)
      (swap! lane assoc :closed? true :waiting [])
      (.notifyAll ^Object lane))
    (some-> @request :decision (deliver :stop))
    (.join thread (long end-limit-ms))
    (finally
      (try ((:close! @post))
           (finally (when (realized? chat) ((:close! @chat))))))))

(defn- to-its-end!
  "Runs f, also if the caller is interrupted meanwhile. A chat that is closed only in part
  could keep its lock. The caller still finds its interrupt afterwards."
  [f]
  (.join (CompletableFuture/runAsync ^Runnable f (reify Executor (execute [_ work] (Thread/startVirtualThread work))))))

(defn serve!
  "Opens the chat of these settings, a new one or the one in :resume, and holds it until a
  client closes it. Calls claim! with its ID when it is open, but before a client can reach
  it. An error of claim! ends it and gives its lock back. Calls
  ready! with the ID when clients can reach it. Returns nil after a close. Throws if the
  chat cannot open or go on. An interrupt of the caller ends the chat and all of its work.

  `a2a/serve!` gets the session with :desktop!, a function of an action and its fields."
  [settings claim! ready!]
  (let [settings (owned settings)
        host {:lane (atom {:waiting [] :stopping (doto (promise) (deliver true))})
              :post (promise) :chat (promise) :finished (promise)
              :request (atom nil) :asking (ReentrantLock. true)}
        ^Thread thread (.unstarted (Thread/ofVirtual) #(run-lane! host))
        event! (partial event! host)
        post (a2a/open settings event!)]
    (deliver (:post host) post)
    (try
      (let [{:keys [id ledger] :as session}
            (session/open-session
             (assoc settings :post post :event! event! :steer! (partial steer! host) :approve (partial ask! host)
                    :asked #(some-> @(:request host) (select-keys [:id :action])) :answer-asked! (partial answer! host)))]
        (deliver (:chat host) session)
        (claim! id)
        ;; A turn that a crash cut off waits for the person here, so no later terminal may
        ;; go on with it by itself.
        (ledger/remove! ledger :turn "now")
        (session/warm! session)
        (a2a/serve! post (assoc session :closable true :desktop! (partial action! host)))
        (.start thread)
        (ready! id)
        (take-up! host)
        (let [outcome @(:finished host)]
          (when (instance? Throwable outcome) (throw outcome))
          (a2a/cancel! post "The chat was closed.")
          nil))
      (finally (to-its-end! #(end! host thread))))))
