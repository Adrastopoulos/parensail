(ns parensail.session.watch
  "What a person sees of an open chat on another screen: a bounded snapshot with a
  :generation and a :cursor, and a wait for the next one. Each field is chosen here by
  name, so private reasoning, the arguments of tool calls and settings stay out."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.goal :as goal]
            [parensail.agent.jobs :as jobs]
            [parensail.config :as config]
            [parensail.hooks :as hooks]
            [parensail.protocol.a2a.inbox :as inbox]
            [parensail.session.activity :as activity]
            [parensail.session.attachment :as attachment])
  (:import [java.util.concurrent CompletableFuture TimeUnit TimeoutException]))

(def ^:private wait-ms "The longest wait of a reader that is up to date." 20000)
(def ^:private message-limit "The most messages in a view." 200)
(def ^:private view-limit "The most characters of all messages in a view." 200000)
(def ^:private text-limit "The most characters of one message or question." 16000)
(def ^:private result-limit "The most characters of a tool result." 4000)
(def ^:private notice-limit 20)

(defn- cut [^String text limit]
  (if (<= (count text) limit)
    text
    (let [end (if (Character/isHighSurrogate (.charAt text (dec limit))) (dec limit) limit)]
      (str (subs text 0 end) "\n[Cut here. The rest is only in the chat itself.]"))))

;; Messages

(defn- app-prompt
  "What the person reads for a prompt that the app wrote, or nil for their own words."
  [text]
  (cond
    ;; The core and the server both start their notifications with this.
    (str/starts-with? text "Background notification, not a new instruction") "The chat goes on after news from the background."
    (goal/prompt? text) "The chat works on its goal."
    (inbox/notification? text) "A message from another agent has come."))

(defn- message
  "One message of the chat as the person sees it, or nil if it has nothing to show."
  [index {:keys [role content images failed skipped?]}]
  (let [content (str content)
        user? (= "user" role)
        app (when user? (app-prompt content))
        text (or app (if user? (attachment/without-embedded content) content))
        text (if (str/blank? text) (str/join "\n" (map attachment/placeholder images)) text)]
    (when-not (str/blank? text)
      {:id (str "m" index) :role (if app "notice" role) :failed (boolean (or failed skipped?))
       :text (cut text (if (= "tool" role) result-limit text-limit))})))

(defn- prompted? [{:keys [pending pending-images]}] (boolean (or pending (seq pending-images))))

(defn- unfinished
  "How many results at the end only hold the place of cells that this turn still runs."
  [{:keys [messages running-effort] :as state}]
  (if (and running-effort (seq messages) (not (prompted? state)))
    (count (take-while #(and (= "tool" (:role %)) (:skipped? %)) (rseq messages)))
    0))

(defn- streaming?
  "Whether a reply belongs behind these messages. A saved reply changes them, so it
  never shows twice."
  [live {:keys [messages pending]}]
  (and live (identical? messages (:messages live)) (identical? pending (:pending live))))

(defn- latest
  "The last messages that fit in a view."
  [earlier? items]
  (let [sizes (rest (reductions + 0 (map (comp count :text) (rseq items))))
        kept (min message-limit (count (take-while #(<= % view-limit) sizes)))
        items' (subvec items (- (count items) kept))]
    (if (or earlier? (< kept (count items)))
      (into [{:id "earlier" :role "notice" :text "Earlier messages are not shown here." :failed false}] items')
      items')))

(defn- transcript
  "The saved messages, the prompt of the turn that runs and the reply that is being
  written. An ID is the place in the chat, so a message keeps it when it is saved."
  [{:keys [live notices]} {:keys [messages pending pending-images] :as state}]
  (let [all (cond-> (subvec messages 0 (- (count messages) (unfinished state)))
              (prompted? state) (conj {:role "user" :content pending :images pending-images})
              (streaming? live state) (conj {:role "assistant" :content (str/join (:parts live))}))
        start (max 0 (- (count all) message-limit))
        items (concat (for [{:keys [at number text]} notices :when (<= start at)]
                        [[at 0 number] {:id (str "n" number) :role "notice" :text text :failed false}])
                      (for [i (range start (count all)) :let [shown (message i (nth all i))] :when shown]
                        [[i 1 0] shown]))]
    (latest (pos? start) (mapv second (sort-by first items)))))

;; The other fields

(defn- meter-view
  "Counters that nobody reported are absent, because they are unknown and not zero."
  [{:keys [meter settings]} {:keys [model usage previous-input]}]
  (let [{:keys [cost priced reports] :as totals} (activity/snapshot meter)
        {:keys [model-window]} settings
        context (or (:input usage) previous-input)
        limit (when model (if model-window (model-window model) (config/context-window settings model)))]
    (cond-> (select-keys totals [:input :output :cache-read :cache-write])
      context (assoc :context context)
      limit (assoc :limit limit)
      ;; The cost of some requests is not the cost of the chat.
      (and cost (= priced reports)) (assoc :dollars (/ cost 1e6)))))

(defn- question-view [{:keys [question]}]
  ;; Without an ID, the request is not on the screen yet and has no answer.
  (when-let [{:keys [id text folder]} (question)]
    (when id {:id id :text (str text) :folder (str folder)})))

(defn- activity-view
  "The cells of the turn and the work beside it. The label of a job can be code or a
  command line, so only the title that a cell was given shows."
  [{:keys [background]} {:keys [cells titles]} busy?]
  (into (if busy? (mapv (fn [{:keys [id title]}] {:id id :label (or title "Cell") :state "running"}) cells) [])
        (for [{:keys [id kind state]} (jobs/listing background) :when (= :running state)]
          {:id id :state (name state)
           :label (or (titles id) (case kind :cell "Cell in the background" :agent "Agent" :message "Message to another chat" "Command"))})))

(defn- running [{:keys [state step]} {:keys [cells]} streaming?]
  (case state
    "asks" "Waiting for your answer"
    "works" (cond
              (seq cells) (or (some :title (rseq cells)) "Running a cell")
              (= "model" step) (if streaming? "Writing" "Thinking")
              :else "Working")
    nil))

(defn- closed? [{:keys [closed session]}] (or @closed (jobs/closed? (:background session))))

(defn- summarized [{:keys [session] :as tracker} {:keys [title jobs quietSeconds] condition :state}]
  (let [{:keys [id state settings]} session
        workspace (str (:workspace settings))]
    (cond-> {:id id :workspace workspace :title (or title (.getName (io/file workspace))) :state condition :model (:model @state)
             :jobs jobs :quietSeconds quietSeconds :attachable (not (closed? tracker))}
      (:closable session) (assoc :closable true))))

(defn- refresh-activity! [{:keys [session seen] :as tracker}]
  ;; Only an operator opening or refreshing the view reads this. Never block a turn,
  ;; hold the snapshot lock during a hook, or pass it the functions for talking to the model.
  (when-let [reader (get-in session [:hooks-run :hooks :activity])]
    (let [{:keys [value]} (hooks/run-limited 2000 #(reader {:session (:id session)}))
          rows (if (and (vector? value) (<= (count value) 100)
                        (every? (fn [row] (every? #(string? (get row %)) [:id :label :state])) value))
                 (mapv (fn [i {:keys [id label state]}]
                         {:id (str "external-" i "-" (cut id 128)) :label (cut label 300) :state (cut state 300)})
                       (range) value)
                 [{:id "external" :label "Activity" :state "Unavailable"}])]
      (when-not (closed? tracker) (swap! seen assoc :activity rows)))))

(defn- content [{:keys [session seen] :as tracker}]
  (let [;; Before the state: a reply that is saved meanwhile then shows once.
        seen @seen
        state @(:state session)
        condition ((:condition session))]
    (assoc (summarized tracker condition)
           :messages (transcript seen state) :question (question-view session)
           :activity (into (activity-view session seen (some? (:running-effort state))) (:activity seen))
           :meter (meter-view session state) :running (running condition seen (streaming? (:live seen) state)))))

(defn- current!
  "The snapshot of this moment. The cursor grows if a reader can see a difference."
  [{:keys [last generation] :as tracker}]
  (locking last
    (when (closed? tracker) (throw (ex-info "This chat is closed. Open it again." {:closed true})))
    (let [now (content tracker)
          ;; Silence grows by itself, and is no change.
          known (dissoc now :quietSeconds)]
      (when-not (= known (:known @last)) (swap! last #(assoc % :known known :cursor (inc (:cursor %)))))
      (assoc now :generation generation :cursor (:cursor @last)))))

;; Changes. All of this runs on the thread that made the change, so it takes no lock.

(defn- signal! [{:keys [signal]}]
  (let [[^CompletableFuture before] (reset-vals! signal (CompletableFuture.))]
    (.complete before true)))

(defn- written [live {:keys [messages pending] :as state} text]
  (let [live (if (streaming? live state) live {:messages messages :pending pending :parts [] :size 0})]
    (cond-> live
      ;; One more than the limit is enough to know that it was cut.
      (<= (:size live) text-limit) (-> (update :parts conj text) (update :size + (count text))))))

(defn- heard
  "What the tracker keeps of an event, beside what the session has itself."
  [{:keys [told] :as seen} {:keys [type id title text address] job :running} {:keys [messages running-effort] :as state} entries]
  (case type
    ;; A computed answer comes once more after it was saved. Then no turn runs.
    :delta (cond-> seen (and running-effort (string? text)) (update :live written state text))
    ;; The next try writes the reply from its beginning.
    :retry (dissoc seen :live)
    :cell (update seen :cells conj {:id id :title title})
    :result (let [title (some #(when (= id (:id %)) (:title %)) (:cells seen))]
              (cond-> (update seen :cells (partial filterv #(not= id (:id %))))
                (and job title) (update :titles #(assoc (select-keys % (keys entries)) job title))))
    ;; An address to sign in is only for the terminal.
    :notice (if (and (string? text) (not address))
              (-> seen
                  (assoc :told (inc told))
                  (update :notices #(vec (take-last notice-limit (conj % {:number told :text (cut text result-limit)
                                                                          :at (+ (count messages) (if (prompted? state) 1 0))})))))
              seen)
    seen))

(defn changed!
  "Takes an event of the session. Call it from :event!, on the same thread and in the same
  order. Call it also with {:type :question} each time the request on the screen opens or
  closes, because the session does not hold that. Returns nil, and never waits."
  [{:keys [seen session] :as tracker} {:keys [type] :as event}]
  ;; These come often, and a view has nothing of them.
  (when-not (#{:output :writing} type)
    (let [state @(:state session), {:keys [entries]} @(:background session)]
      (swap! seen heard event state entries)
      (signal! tracker)))
  nil)

(defn- sources [{:keys [state meter asking background]}] [state meter asking background])

(defn- asks-model? [meter] (some #{:provider} (:running meter)))

(defn open
  "Starts to follow an open session. Each tracker has a :generation of its own. Close it
  before another one replaces it."
  [session]
  (let [tracker {:session session :generation (str (random-uuid)) :closed (atom false)
                 :seen (atom {:live nil :cells [] :titles {} :notices [] :told 0})
                 :last (atom {:cursor 0}) :signal (atom (CompletableFuture.))}]
    (doseq [source (sources session)]
      (add-watch source [::changes (:generation tracker)]
                 (fn [_ source before now]
                   ;; A new request does not continue the reply of one that was cut off.
                   (when (and (identical? source (:meter session)) (asks-model? now) (not (asks-model? before)))
                     (swap! (:seen tracker) dissoc :live))
                   (when-not (identical? before now) (signal! tracker)))))
    tracker))

(defn summary
  "What a list of chats shows of this one."
  [{:keys [session] :as tracker}]
  (summarized tracker ((:condition session))))

(defn view
  "The snapshot of the chat now. A reader that has just this generation and cursor waits for
  the next one, at most 20 seconds, and then gets nil. An interrupt ends the wait. Throws
  with :closed in its data if the tracker or its session is closed, also during a wait."
  [{:keys [signal] :as tracker} generation cursor]
  (when (and (nil? generation) (not (closed? tracker))) (refresh-activity! tracker))
  (let [end (+ (System/nanoTime) (* 1000000 (long wait-ms)))]
    (loop []
      (let [;; Before the snapshot, so that no change between the two is lost.
            ^CompletableFuture change @signal
            now (current! tracker)
            left (- end (System/nanoTime))]
        (cond
          (not (and (= generation (:generation now)) (= cursor (:cursor now)))) now
          (and (pos? left) (try (.get change left TimeUnit/NANOSECONDS) (catch TimeoutException _ false))) (recur)
          :else nil)))))

(defn close!
  "Stops following. Readers that wait end at once. The session goes on."
  [{:keys [closed session generation] :as tracker}]
  (reset! closed true)
  (run! #(remove-watch % [::changes generation]) (sources session))
  (signal! tracker)
  nil)
