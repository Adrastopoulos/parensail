(ns parensail.protocol.a2a.inbox
  "What other agents want of a chat, in the order in which it came: messages that a turn
  answers, and notes that only wait to be read. A message is a task of the protocol, so
  the SDK's store keeps it over a restart. The notes are saved here."
  (:require [parensail.session.ledger :as ledger]))

(def ^:private message-limit 32)
(def ^:private note-limit 100)

(defn open
  "The inbox of a chat with the notes that its ledger has."
  [ledger]
  (let [{:strs [notes attention]} (ledger/entries ledger :inbox)]
    {:ledger ledger
     :messages (atom [])
     :notes (atom {:unread (vec notes) :new? (boolean (seq notes))})
     :attention (atom attention)}))

;; Messages

(defn notification?
  "Whether a prompt only says that a message has come."
  [text]
  (boolean (re-find #"^(?:Message|Reply to your question) from another agent \(" text)))

(defn full? "Whether the agent has to answer or read something before more can come." [{:keys [messages notes]}]
  (or (<= message-limit (count @messages)) (<= note-limit (count (:unread @notes)))))

(defn enter! "Adds a message at the end." [{:keys [messages]} message] (swap! messages conj message))

(defn messages "All messages without an answer." [inbox] @(:messages inbox))

(defn waiting "Those that no turn has taken." [inbox] (remove :taken? (messages inbox)))

(defn- change-one [messages id f] (mapv #(if (= id (:id %)) (f %) %) messages))

(defn take! "The next message for a turn, or nil." [{:keys [messages]}]
  (let [next-of (fn [all] (first (remove :taken? all)))]
    (next-of (first (swap-vals! messages (fn [all] (change-one all (:id (next-of all)) #(assoc % :taken? true))))))))

(defn give-back! "Lets another turn take a message, because this one was cut off." [{:keys [messages]} id]
  (swap! messages change-one id #(assoc % :taken? false :again? true)))

(defn remove! "Takes a message out. Returns it, or nil if it has ended already." [{:keys [messages]} id]
  (some #(when (= id (:id %)) %) (first (swap-vals! messages (fn [all] (filterv #(not= id (:id %)) all))))))

;; Notes

(defn note! "Adds a note." [{:keys [ledger notes]} note]
  (locking notes
    (reset! notes {:unread (ledger/put! ledger :inbox "notes" (conj (:unread @notes) note)) :new? true})))

(defn unread [{:keys [notes]}] (:unread @notes))

(defn news!
  "All unread notes if one came since the last call, or else nil."
  [{:keys [notes]}]
  (let [[{:keys [unread new?]}] (swap-vals! notes assoc :new? false)] (when new? (not-empty unread))))

(defn news-again! "The agent has not got the last news." [{:keys [notes]}] (swap! notes #(assoc % :new? (boolean (seq (:unread %))))))

(defn read! "Takes the oldest notes, together at most size characters, but at least one." [{:keys [notes]} size]
  (locking notes
    (let [{:keys [unread]} @notes
          n (max 1 (count (take-while #(<= % size) (rest (reductions + 0 (map (comp count :text) unread))))))
          [taken left] (split-at n unread)]
      (swap! notes assoc :unread (vec left))
      taken)))

(defn saved!
  "The conversation is saved with the notes that the agent has read, so they can go."
  [{:keys [ledger notes]}]
  (locking notes
    (let [{:keys [unread saved]} @notes]
      (when-not (= unread saved)
        (ledger/put! ledger :inbox "notes" unread)
        (swap! notes assoc :saved unread)))))

;; What may wake the chat

(defn attention "The callers in :know, whose messages are all notes, and the :minutes after which a note wakes the chat." [inbox]
  @(:attention inbox))

(defn attention! [{:keys [ledger attention]} value] (reset! attention (ledger/put! ledger :inbox "attention" value)))
