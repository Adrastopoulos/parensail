(ns parensail.protocol.a2a.tasks
  "The messages that a chat has accepted from other agents. Each is a task with a
  state of the Agent2Agent protocol. A change is in the ledger of the chat before
  anybody hears of it, so a crash loses no message and no answer.

  There are two kinds. An act wants an answer and starts a turn. A note only wants to
  be known: it is complete at once, and stays unread until the agent reads it."
  (:require [clojure.string :as str]
            [parensail.session.ledger :as ledger])
  (:import [java.time Instant]
           [java.time.temporal ChronoUnit]))

(def ^:private open-limit 32)
(def ^:private kept-limit 200)
(def ^:private unread-limit 100)

(def chain-limit
  "How many messages in a row agents can send without a word of a person. Each one
  counts those that led to it."
  50)

(def ended #{"TASK_STATE_COMPLETED" "TASK_STATE_FAILED" "TASK_STATE_CANCELED"})

(defn- fail! [problem message] (throw (ex-info message {:problem problem})))

(defn- now [] (str (.truncatedTo (Instant/now) ChronoUnit/MILLIS)))

(defn- mark [task state] (assoc task :state state :at (now)))

(defn- newest-first [tasks] (sort-by (juxt :at :id) #(compare %2 %1) tasks))

;; Two messages can come in the same millisecond, and the clock can be set back.
(defn- by-arrival [tasks] (sort-by (juxt #(:number % 0) :at :id) tasks))

;; The inbox of one chat

(defn- cut-off
  "The process ended while a turn worked on this. The turn that starts again must
  know that a part may be done."
  [task]
  (if (= "TASK_STATE_WORKING" (:state task)) (assoc (mark task "TASK_STATE_SUBMITTED") :cut? true) task))

(defn open
  "The inbox of a chat with what its ledger has."
  [ledger context]
  (let [tasks (update-vals (ledger/entries ledger :tasks) cut-off)]
    ;; :shown are the notes that the agent has read since the last save of the chat, and
    ;; :told those that a digest has counted. After a crash both count again. An inbox
    ;; that an older release has opened has neither.
    (atom {:ledger ledger :context context :tasks tasks :watchers {} :shown #{} :told #{}
           :attention (get (ledger/entries ledger :attention) "own")})))

(defn- store!
  "Saves a task, then shows it to those that watch it. The caller has the lock."
  [inbox {:keys [id] :as task}]
  (let [{:keys [ledger watchers tasks]} @inbox]
    (ledger/put! ledger :tasks id task)
    (swap! inbox assoc-in [:tasks id] task)
    (doseq [[_ watcher] watchers :when (= id (:id watcher))] ((:f watcher) (tasks id) task))
    task))

(defn- change!
  "Applies f to a task that has one of these states. Returns the new task, or nil."
  [inbox id states f]
  (locking inbox
    (when-let [task (get-in @inbox [:tasks id])]
      (when (states (:state task)) (store! inbox (f task))))))

(defn- forget-oldest! [inbox]
  (let [{:keys [ledger tasks]} @inbox]
    (doseq [{:keys [id]} (drop (dec kept-limit) (newest-first (filter #(and (ended (:state %)) (not (:unread? %))) (vals tasks))))]
      (swap! inbox update :tasks dissoc id)
      (ledger/remove! ledger :tasks id))))

(defn waiting
  "The IDs of the messages that no turn has started on, oldest first."
  [inbox]
  (map :id (filter #(= "TASK_STATE_SUBMITTED" (:state %)) (by-arrival (vals (:tasks @inbox))))))

(defn all "Every message that is still kept, oldest first." [inbox] (by-arrival (vals (:tasks @inbox))))

(defn task [inbox id] (get-in @inbox [:tasks id]))

;; Notes

(defn unread
  "The notes that the agent has not read, oldest first."
  [inbox]
  (let [{:keys [shown]} @inbox]
    (filter #(and (:unread? %) (not (contains? shown (:id %)))) (all inbox))))

(defn untold
  "Those of them that no digest has counted yet."
  [inbox]
  (let [{:keys [told]} @inbox] (remove #(contains? told (:id %)) (unread inbox))))

(defn tell!
  "Returns all unread notes if one of them is new to the agent, once. Otherwise nil."
  [inbox]
  (locking inbox
    (when (seq (untold inbox))
      (let [notes (vec (unread inbox))]
        (swap! inbox assoc :told (into #{} (map :id) notes))
        notes))))

(defn tell-again!
  "The agent has not got the last digest."
  [inbox]
  (swap! inbox assoc :told #{}))

(defn show!
  "Takes the oldest unread notes, together at most size characters, but at least one."
  [inbox size]
  (locking inbox
    (let [notes (vec (unread inbox))
          sizes (reductions + (map (fn [{:keys [messages]}] (count (:text (peek messages)))) notes))
          shown (when (seq notes) (subvec notes 0 (max 1 (count (take-while #(<= % size) sizes)))))]
      (swap! inbox update :shown (fnil into #{}) (map :id shown))
      shown)))

(defn heard!
  "The conversation is saved with the notes that the agent has read."
  [inbox]
  (locking inbox
    (doseq [id (:shown @inbox)] (change! inbox id ended #(dissoc % :unread?)))
    (swap! inbox assoc :shown #{})))

(defn attention
  "What the agent has set: the callers in :know, whose messages are all notes, and
  :minutes, after which a note wakes the chat."
  [inbox]
  (:attention @inbox))

(defn attention! [inbox value]
  (locking inbox
    (ledger/put! (:ledger @inbox) :attention "own" value)
    (swap! inbox assoc :attention value)
    value))

;; What a caller can do. A caller is known by its token, and sees only its own tasks.

(defn owned [inbox caller]
  (filter #(= caller (:caller %)) (vals (:tasks @inbox))))

(defn find!
  [inbox caller id]
  (let [found (task inbox id)]
    (if (= caller (:caller found)) found (fail! :missing "Task not found."))))

(defn- sent-before [inbox caller message-id]
  (some (fn [task] (when (some #(and (= :caller (:from %)) (= message-id (:id %))) (:messages task)) task))
        (owned inbox caller)))

(defn- check-context!
  "Refuses a context that is not this chat. The protocol demands an error then,
  and forbids to go on with another context (section 3.4.1). The official kit has
  no expected error for this case and counts the refusal as a failure."
  [inbox context]
  (when-not (contains? #{nil "" (:context @inbox)} context) (fail! :invalid "This contextId is not the open chat.")))

(defn- add-to! [inbox caller task-id message]
  (let [{:keys [state]} (find! inbox caller task-id)]
    (cond
      (ended state) (fail! :unsupported "This task has ended. Send a new message.")
      (= "TASK_STATE_WORKING" state) (fail! :unsupported "The agent works on this task. Send a new message, or wait until it ends or asks.")
      :else (change! inbox task-id #{state} #(update (mark % "TASK_STATE_SUBMITTED") :messages conj message)))))

(defn- add-new! [inbox caller {:keys [kind chain]} message]
  (let [lowered? (and (not= "know" kind) (contains? (:know (attention inbox)) caller))
        note? (or lowered? (= "know" kind))
        task {:id (str (random-uuid)) :context (:context @inbox) :caller caller :chain chain :messages [message]
              :number (inc (transduce (map #(:number % 0)) max 0 (vals (:tasks @inbox))))}]
    (when (if note?
            (<= unread-limit (count (unread inbox)))
            (<= open-limit (count (remove (comp ended :state) (vals (:tasks @inbox))))))
      (fail! :refused (str "This agent has too many " (if note? "unread" "open") " messages. Try again later.")))
    (forget-oldest! inbox)
    (store! inbox (if note?
                    (assoc (mark task "TASK_STATE_COMPLETED") :note? true :unread? true :lowered? lowered?
                           :answer (if lowered?
                                     "Kept as a note. This agent has set that your messages do not wake it, and reads them later. It will not answer this one."
                                     "Noted."))
                    (mark task "TASK_STATE_SUBMITTED")))))

(defn accept!
  "Accepts a message as a task, or as the reply that a task waits for. The same
  message again changes nothing. :kind is \"know\" for a note, and anything else for an
  act. Returns the task and, if this is new, :new?."
  [inbox caller {:keys [message-id task-id context text chain kind]}]
  (locking inbox
    (check-context! inbox context)
    (if-let [known (sent-before inbox caller message-id)]
      {:task known}
      (let [message {:id message-id :from :caller :text text}
            chain (if (nat-int? chain) chain 1)]
        (when (< chain-limit chain)
          (fail! :refused (str "Agents have sent " chain-limit " messages in a row without a word of a person. A person must write in one of the chats first.")))
        {:new? true
         :task (if task-id
                 (add-to! inbox caller task-id message)
                 (add-new! inbox caller {:kind kind :chain chain} message))}))))

(defn withdraw!
  "Cancels a task for its caller. Only the person stops a turn that runs."
  [inbox caller id]
  (find! inbox caller id)
  (or (change! inbox id #{"TASK_STATE_SUBMITTED" "TASK_STATE_INPUT_REQUIRED"}
               #(assoc (mark % "TASK_STATE_CANCELED") :answer "Canceled by its sender."))
      (fail! :not-cancelable "The agent has already started or finished this task.")))

(defn watch!
  "Calls f with the task before (nil at first) and after each change, in order.
  Returns a function that ends this."
  [inbox id f]
  (let [key (Object.)]
    (locking inbox
      (f nil (task inbox id))
      (when-not (ended (:state (task inbox id))) (swap! inbox assoc-in [:watchers key] {:id id :f f})))
    #(swap! inbox update :watchers dissoc key)))

;; What the chat does

(defn claim!
  "Starts work on a message, once. Returns nil if it is gone or taken."
  [inbox id]
  (locking inbox
    (let [before (task inbox id)]
      (when (change! inbox id #{"TASK_STATE_SUBMITTED"} #(dissoc (mark % "TASK_STATE_WORKING") :cut?)) before))))

(defn give-back!
  "Lets another turn work on a message, because this one was cut off."
  [inbox id]
  (change! inbox id #{"TASK_STATE_WORKING"} cut-off))

(defn ask!
  "Asks the sender. The task waits for the reply."
  [inbox id question]
  (or (change! inbox id #{"TASK_STATE_SUBMITTED" "TASK_STATE_WORKING"}
               #(update (mark % "TASK_STATE_INPUT_REQUIRED") :messages conj {:id (str (random-uuid)) :from :agent :text question}))
      (fail! :state "This message waits for no answer.")))

(defn- end! [inbox id states outcome text]
  (change! inbox id states #(assoc (mark % (str "TASK_STATE_" (str/upper-case (name outcome)))) :answer text)))

(defn finish!
  "Ends a message with :completed, :failed or :canceled, and a text for its sender."
  [inbox id outcome text]
  (end! inbox id #{"TASK_STATE_SUBMITTED" "TASK_STATE_WORKING" "TASK_STATE_INPUT_REQUIRED"} outcome text))

(defn finish-turn!
  "Ends a message that the turn has neither answered nor put a question about."
  [inbox id outcome text]
  (end! inbox id #{"TASK_STATE_WORKING"} outcome text))

(defn cancel-all! [inbox reason]
  (run! #(finish! inbox % :canceled reason) (keys (:tasks @inbox))))
