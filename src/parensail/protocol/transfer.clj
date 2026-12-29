(ns parensail.protocol.transfer
  "Conversation messages between the core and the live image. A provider's
  private reasoning stays in the core. The image holds a reference to it, as
  metadata, so code that rewrites a message also loses that reference.")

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

(defn change
  "What turns before into after: a count of leading messages to keep, and the rest."
  [before after]
  (let [same (count (take-while true? (map identical? before after)))]
    {:keep same :tail (pack (subvec after same))}))

(defn apply-change [before {:keys [keep tail]}]
  (when-not (and (nat-int? keep) (<= keep (count before)) (vector? tail))
    (throw (ex-info "Invalid transcript update from the live image." {})))
  (into (subvec before 0 keep) (unpack tail)))
