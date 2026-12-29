(ns parensail.protocol.transfer
  "Conversation messages between the core and the live image. A provider's
  private reasoning stays in the core. The image holds a reference to it, as
  metadata, so code that rewrites a message also loses that reference.

  A conversation has no size limit, but one message of the link has. So a side
  sends only what changed since it last sent the conversation, in pages."
  (:require [parensail.protocol.link :as link]))

(def ^:private page-chars 1000000)

(defn pack [messages]
  (mapv (fn [message]
          (if-let [ref (::ref (meta message))] [message ref] [message]))
        messages))

(defn unpack [packed]
  (mapv (fn [[message ref]] (if ref (with-meta message {::ref ref}) message)) packed))

(defn reference [message]
  (::ref (meta message)))

(defn refer-to [message ref]
  (vary-meta message assoc ::ref ref))

(defn- same? [a b]
  (or (identical? a b)
      (and (= a b) (= (reference a) (reference b)))))

(defn- shared
  "How many messages at the start are the same."
  [before after]
  (let [limit (min (count before) (count after))]
    (loop [i 0]
      (if (and (< i limit) (same? (nth before i) (nth after i))) (recur (inc i)) i))))

(defn- change
  "What turns the vector before into after: a count of leading messages to keep,
  and the rest. Each turn writes a new system prompt in front of the same
  conversation, so :first can replace the first of the messages to keep."
  [before after]
  (let [first? (and (seq before) (seq after) (not (same? (nth before 0) (nth after 0))))
        same (shared (if first? (assoc before 0 (nth after 0)) before) after)]
    (cond-> {:keep same :tail (subvec after same)}
      first? (assoc :first (pack (subvec after 0 1))))))

(defn- size [message]
  (transduce (comp (filter string?) (map count)) + (tree-seq coll? seq message)))

(defn- pages
  "The same change as several that apply one after the other."
  [{:keys [keep tail] :as change}]
  (loop [pages [], page [], chars 0, kept keep, [message & more :as left] (seq tail)]
    (let [n (if left (size message) 0)]
      (cond
        (and left (or (empty? page) (<= (+ chars n) page-chars))) (recur pages (conj page message) (+ chars n) kept more)
        (or (seq page) (empty? pages))
        (let [pages (conj pages (assoc (if (empty? pages) change {}) :keep kept :tail (pack page)))]
          (if left (recur pages [] 0 (+ kept (count page)) left) pages))
        :else pages))))

(defn apply-change
  "The messages after a change. accept gets the vector of those that arrived."
  ([before change] (apply-change before change identity))
  ([before {:keys [keep tail] head :first} accept]
   (when-not (and (nat-int? keep) (<= keep (count before)) (vector? tail)
                  (or (nil? head) (and (vector? head) (= 1 (count head)) (pos? keep))))
     (throw (ex-info "Invalid transcript update from the live image." {})))
   (into (cond-> (subvec before 0 keep) head (assoc 0 (nth (accept (unpack head)) 0)))
         (accept (unpack tail)))))

(defn outlet
  "Sends one conversation as op, a one-way message. The other side has the
  messages of before."
  [link op before]
  {:link link :op op :sent (atom before)})

(defn send!
  "Makes the other side have these messages. Returns whether that needed a change."
  [{:keys [link op sent]} messages]
  (locking sent
    (let [before @sent
          {:keys [keep tail] :as change} (when-not (identical? before messages) (change before messages))
          changed? (boolean (and change (or (:first change) (seq tail) (not= keep (count before)))))]
      (when changed? (run! #(link/tell! link op %) (pages change)))
      (reset! sent messages)
      changed?)))
