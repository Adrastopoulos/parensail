(ns parensail.agent.recall
  "Read-only recall from a caller-supplied transcript snapshot."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.util.regex Pattern]))

(def ^:private roles #{"user" "assistant" "tool"})

(defn- visible? [message]
  (and (map? message)
       (contains? roles (:role message))
       (not (:skipped? message))
       (string? (:content message))
       (not (str/blank? (:content message)))))

(defn- check-messages [messages]
  (when-not (vector? messages)
    (throw (ex-info "Recall needs a vector of messages." {}))))

(defn read-message
  "Read visible text at a one-based transcript position, including gaps in numbering."
  [messages index]
  (check-messages messages)
  (when-not (and (integer? index) (pos? index))
    (throw (ex-info "Use a positive integer message number." {:argument true})))
  (let [message (when (<= index (count messages)) (nth messages (dec index)))]
    (when-not (visible? message)
      (throw (ex-info "No visible message at that position." {:index index})))
    {:index index :role (:role message) :content (:content message)}))

(defn- excerpt [^String text start end]
  ;; Bound the slice before whitespace normalization, even for a very long hit.
  (let [room (max 0 (quot (- 160 (- end start)) 2))
        left (max 0 (- start room))
        right (min (count text) (+ left 160))
        left (max 0 (- right 160))
        left (if (and (pos? left) (< left start) (Character/isLowSurrogate (.charAt text left))) (inc left) left)
        right (if (and (< right (count text)) (Character/isHighSurrogate (.charAt text (dec right))))
                (dec right) right)]
    (str (when (pos? left) "…")
         (-> (subs text left right) (str/replace #"(?U)\s+" " ") str/trim)
         (when (< right (count text)) "…"))))

(defn- call-title [{:keys [name arguments]}]
  (when (and (= name "repl") (string? arguments))
    (let [title (try (get (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw) "title")
                     (catch Exception _ nil))]
      (when (and (string? title) (not (str/blank? title)))
        (excerpt title 0 0)))))

(defn- batch-calls [messages index]
  ;; IDs are local to the assistant turn immediately before this run of results.
  (loop [i (dec index)]
    (when (pos? i)
      (let [{:keys [role tool_calls skipped?]} (nth messages (dec i))]
        (cond
          (= role "tool") (recur (dec i))
          (and (= role "assistant") (not skipped?))
          tool_calls)))))

(defn- result-title [calls call-id]
  (or (when (and (string? call-id) (not (str/blank? call-id)))
        (call-title (some #(when (= call-id (:id %)) (:function %)) calls)))
      "REPL"))

(defn- filters [opts end allow-role?]
  (when-not (map? opts)
    (throw (ex-info "Search filters must be a map." {})))
  (reduce-kv
   (fn [out k v]
     (let [key ({:before :before "before" :before :role :role "role" :role} k)]
       (when (and (not allow-role?) (not= :before key))
         (throw (ex-info "Recent accepts only the before filter." {})))
       (when-not key
         (throw (ex-info "Use only before and role filters." {:argument true})))
       (when (contains? out key)
         (throw (ex-info "Duplicate search filter." {:filter key})))
       (case key
         :before (when-not (and (integer? v) (<= 1 v end))
                   (throw (ex-info (str "Use a before position from 1 to " end ".") {:argument true})))
         :role (when-not (contains? roles v)
                 (throw (ex-info "Use role user, assistant or tool." {:argument true}))))
       (assoc out key v)))
   {} opts))

(defn recent
  "Return the last n visible tool results, oldest first. Optional :before is
  an exclusive one-based transcript position. Excerpts are untrusted text."
  ([messages] (recent messages 8))
  ([messages n] (recent messages n {}))
  ([messages n opts]
   (check-messages messages)
   (when-not (and (integer? n) (<= 1 n 20))
     (throw (ex-info "Use a result count from 1 to 20." {:argument true})))
   (let [end (inc (count messages))
         {:keys [before] :or {before end}} (filters opts end false)]
     (loop [index (dec before), calls nil, results ()]
       (if (or (zero? index) (= n (count results)))
         (vec results)
         (let [{:keys [role content tool_call_id] :as message} (nth messages (dec index))]
           (cond
             (not= role "tool") (recur (dec index) nil results)
             (not (visible? message)) (recur (dec index) calls results)
             :else
             (let [calls (if (and tool_call_id (nil? calls))
                           (or (batch-calls messages index) [])
                           calls)]
               (recur (dec index) calls
                      (conj results {:index index
                                     :title (result-title calls tool_call_id)
                                     :excerpt (excerpt content 0 0)}))))))))))

(defn search
  "Find up to ten visible literal matches, newest first. Optional :before is
  exclusive and one-based; :role selects user, assistant or tool text."
  ([messages query] (search messages query {}))
  ([messages query opts]
   (check-messages messages)
   (when-not (and (string? query) (not (str/blank? query)))
     (throw (ex-info "Search needs nonblank text." {})))
   (let [end (inc (count messages))
         {:keys [before role] :or {before end}} (filters opts end true)
         flags (bit-or Pattern/LITERAL Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE)
         matcher (.matcher (Pattern/compile query flags) "")]
     (loop [index (dec before), hits []]
       (if (or (zero? index) (= 10 (count hits)))
         hits
         (let [message (nth messages (dec index))
               content (:content message)]
           (recur (dec index)
                  (if (and (or (nil? role) (= role (:role message)))
                           (visible? message)
                           (.find (.reset matcher ^String content)))
                    (conj hits {:index index :role (:role message)
                                :excerpt (excerpt content (.start matcher) (.end matcher))})
                    hits))))))))

(defn lookup
  "Search by string, or read one visible message by positive integer position."
  ([messages value]
   (cond
     (string? value) (search messages value)
     (integer? value) (read-message messages value)
     :else (throw (ex-info "Use search text or a positive integer message number." {:argument true}))))
  ([messages query opts] (search messages query opts)))
