(ns parensail.protocol.desktop
  "Relays the chats of this computer to a desktop client, as JSON Lines on stdin and
  stdout. Requests run one at a time and in order. A long read on a thread of its own
  follows the one chat that the client watches. The caller supplies the functions that
  reach the chats, so no address and no secret of a chat is needed here."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.io IOException Reader Writer]
           [java.nio.charset StandardCharsets]
           [java.util LinkedHashSet]
           [java.util.concurrent ExecutorService Executors Future Semaphore TimeUnit]))

(def ^:private text-limit (* 64 1024))
;; JSON can write one character as six, and the other fields need room too.
(def ^:private line-limit (* 8 text-limit))
(def ^:private waiting-limit 32)
(def ^:private used-limit 10000)
(def ^:private error-limit 300)
(def ^:private close-ms 30000)

(defn- refuse! [message] (throw (ex-info message {})))

(defn- plain-text?
  "Whether x is Unicode text that is not blank, within the limit and without NUL."
  [limit x]
  (and (string? x) (<= (count x) limit) (not (str/blank? x)) (not (str/includes? x "\u0000"))
       (.canEncode (.newEncoder StandardCharsets/UTF_8) ^String x)))

(defn- canonical-uuid? [x]
  (and (string? x) (= x (str (parse-uuid x)))))

(def ^:private fields
  "What each field of a request must be. A field means the same in every operation."
  {:chat [canonical-uuid? "chat must be the UUID of a chat."]
   :generation [canonical-uuid? "generation must be the UUID from the view of the chat."]
   :cursor [nat-int? "cursor must be a whole number from 0."]
   :text [#(plain-text? text-limit %) (str "text must be Unicode text of 1 to " text-limit " characters, not blank and without NUL.")]
   :question [#(plain-text? 200 %) "question must be the ID of the question."]
   :allow [boolean? "allow must be true or false."]
   :workspace [#(and (plain-text? 4096 %) (str/starts-with? % "/")) "workspace must be an absolute path."]})

(def ^:private operations
  {"list" {}
   "open" {:required #{:workspace} :optional #{:chat}}
   "watch" {:required #{:chat} :optional #{:generation :cursor}}
   "unwatch" {:required #{:chat}}
   "send" {:required #{:chat :generation :text}}
   "stop" {:required #{:chat :generation}}
   "close" {:required #{:chat :generation}}
   "answer" {:required #{:chat :generation :question :allow}}})

(defn- request-id? [x] (plain-text? 128 x))

(defn- parse
  "The JSON object of a line, or nil."
  [line]
  (when (string? line)
    (let [request (try (json/read-str line :key-fn keyword :extra-data-fn json/on-extra-throw)
                       (catch Exception _ nil)
                       ;; Deeply nested arrays.
                       (catch StackOverflowError _ nil))]
      (when (map? request) request))))

(defn remember!
  "Returns whether the ID is new. The caller serializes access to the last 10,000 IDs."
  [^LinkedHashSet used id]
  (when (.add used id)
    (when (< used-limit (.size used)) (.removeFirst used))
    true))

(defn- check!
  "The request without empty optional fields. Throws if any part of it is wrong."
  [used {:keys [id op] :as request}]
  (when-not request
    (refuse! (str "Expected one JSON object of at most " line-limit " characters on each line.")))
  (when-not (request-id? id) (refuse! "id must be a string of 1 to 128 characters."))
  (when-not (remember! used id)
    (refuse! "This id was used before, so the request did not run. Give each request a new id."))
  (let [{:keys [required optional]} (or (operations op) (refuse! "Unknown operation."))
        given (into {} (remove (fn [[k v]] (and (nil? v) (contains? optional k)))) (dissoc request :id :op))]
    (when-let [unknown (first (remove (into #{} cat [required optional]) (keys given)))]
      (refuse! (str "Unknown field for " op ": " (name unknown))))
    (doseq [field (into (set required) (keys given))
            :let [[valid? message] (fields field)]]
      (when-not (valid? (get given field)) (refuse! message)))
    (assoc given :id id :op op)))

(def ^:private summary-keys
  [:id :workspace :title :state :model :jobs :quietSeconds :attachable :closable])

(defn- summary
  "Only what the contract names. The rest, such as an address or a secret, stays here."
  [chat]
  (when-not (and (map? chat) (canonical-uuid? (:id chat))) (refuse! "The summary of a chat is invalid."))
  (select-keys chat summary-keys))

(defn- pick-each [items ks] (mapv #(select-keys % ks) items))

(defn- checked-view
  "The view with only what the contract names. Throws if it is not one of this chat."
  [chat {:keys [id generation cursor] :as view}]
  (when-not (and (map? view) (= chat id) (canonical-uuid? generation) (nat-int? cursor))
    (refuse! "The view of the chat is invalid. Watch the chat again."))
  (cond-> (select-keys view (into summary-keys [:generation :cursor :messages :question :activity :meter :running]))
    (:messages view) (update :messages pick-each [:role :text :id :failed])
    (:question view) (update :question select-keys [:id :text :folder])
    (:activity view) (update :activity pick-each [:id :label :state])
    (:meter view) (update :meter select-keys [:input :output :cache-read :cache-write :context :limit :dollars])))

(defn- write!
  "Writes one line. Returns whether the client can still get it."
  [{:keys [^Writer out lock ended?]} ^String line]
  (locking lock
    (when-not @ended?
      (try
        (.write out (str line "\n"))
        (.flush out)
        true
        (catch IOException _ (reset! ended? true) false)))))

(defn- selected? [{:keys [selection]} token] (identical? token (:token @selection)))

(defn- deselect!
  "Stops the long read. After this returns, no update for its chat is written. The
  lock also keeps the interrupt away from a write, which could close the output."
  [{:keys [lock selection]}]
  (locking lock
    (some-> ^Future (:task @selection) (.cancel true))
    (reset! selection nil)))

(defn- read-change!
  "Waits for a view other than the shown one. Returns nil if there is none yet."
  [{:keys [view!]} {:keys [id generation cursor]}]
  (when-let [found (view! id generation cursor)]
    (let [view (checked-view id found)]
      (when (or (not= generation (:generation view)) (< cursor (:cursor view)))
        {:view view
         :line (json/write-str {:event "update" :chat id :generation (:generation view)
                                :cursor (:cursor view) :view view})}))))

(defn- follow!
  "The owner blocks each read until something changes. A failed read ends this watch;
  only the operator can select the chat again."
  [{:keys [lock] :as connection} token initial]
  (letfn [(publish! [line]
            (locking lock (and (selected? connection token) (write! connection line))))]
    (loop [shown initial]
      (when (selected? connection token)
        (let [change (try (read-change! connection shown)
                          (catch InterruptedException _ ::ended)
                          (catch Exception _ ::unavailable))]
          (cond
            (= ::ended change) nil
            (= ::unavailable change)
            (publish! (json/write-str {:event "unavailable" :chat (:id shown) :generation (:generation shown)}))
            (nil? change) (recur shown)
            (publish! (:line change)) (recur (:view change))))))))

(defn- select! [{:keys [lock selection ^ExecutorService watches] :as connection} view]
  (locking lock
    ;; After the end of the input nobody is left to follow a chat for.
    (when-not (.isShutdown watches)
      (let [token (Object.)
            ^Callable work (bound-fn [] (follow! connection token view))]
        (reset! selection {:token token :chat (:id view)})
        (swap! selection assoc :task (.submit watches work))))))

(defn- perform! [{:keys [list! open! view! act! selection] :as connection}
                 {:keys [op chat workspace] :as request}]
  (case op
    "list" (mapv summary (list!))
    "open" (summary (open! workspace chat))
    ;; Without a position, because the first answer never waits for a change.
    "watch" (do (deselect! connection)
                (checked-view chat (view! chat nil nil)))
    ;; A late request for the previous chat must not end the watch of the next one.
    "unwatch" (do (when (= chat (:chat @selection)) (deselect! connection))
                  true)
    ("answer" "close") (true? (act! chat op (dissoc request :op :chat)))
    ("send" "stop") (or (true? (act! chat op (dissoc request :op :chat)))
                        (refuse! "The chat did not accept the request. Look at its current state first."))))

(defn- safe-text
  "One short line without web addresses, tokens and control characters."
  [text]
  (let [line (-> text
                 (str/replace #"(?i)\b(?:https?|wss?)://\S+" "[address]")
                 (str/replace #"[A-Za-z0-9_-]{40,}" "[hidden]")
                 (str/replace #"[\p{Cntrl}\p{Cf}\s]+" " ")
                 str/trim)]
    (subs line 0 (min error-limit (count line)))))

(defn- explain [op e]
  (cond
    (and (instance? clojure.lang.ExceptionInfo e) (not (str/blank? (ex-message e)))) (safe-text (ex-message e))
    (contains? #{"open" "send" "stop" "close" "answer"} op)
    "The request failed, and it is unknown whether it had an effect. Check the chat before you repeat it."
    :else "The request failed. Try it again."))

(defn- handle!
  "Runs one request and writes its reply. Without a client that can get the reply, the
  request does not run."
  [{:keys [used ended?] :as connection} line]
  (when-not @ended?
    (let [{:keys [id op] :as request} (parse line)
          id (when (request-id? id) id)
          [reply view] (try
                         (let [result (perform! connection (check! used request))]
                           [(json/write-str {:id id :result result}) (when (= "watch" op) result)])
                         (catch Throwable e [(json/write-str {:id id :error (explain op e)})]))]
      ;; The first update comes after the reply with the snapshot that it replaces.
      (when (and (write! connection reply) view) (select! connection view)))))

(defn- read-line!
  "The next line, ::too-long for one above the limit, or nil at the end."
  [^Reader in]
  (let [line (StringBuilder.)]
    (loop [size 0]
      (let [c (try (.read in) (catch IOException _ -1))]
        (cond
          (and (neg? c) (zero? size)) nil
          (or (neg? c) (= 10 c)) (if (< line-limit size) ::too-long (str line))
          :else (do (when (< size line-limit) (.append line (char c)))
                    (recur (inc size))))))))

(defn- close!
  "Stops the long read, lets accepted requests finish, and never stops a chat."
  [{:keys [lock ended? ^ExecutorService watches] :as connection} ^ExecutorService requests]
  (let [deadline (+ (System/nanoTime) (* close-ms 1000000))]
    (locking lock
      (deselect! connection)
      (.shutdown watches))
    (.shutdown requests)
    (doseq [^ExecutorService executor [requests watches]]
      (.awaitTermination executor (- deadline (System/nanoTime)) TimeUnit/NANOSECONDS))
    ;; What still hangs gets no interrupt, because that could end a chat that opens.
    (reset! ended? true)))

(defn serve!
  "Serves one desktop client on *in* and *out* until *in* ends. Then stops the long
  read, finishes the accepted requests, and returns within 30 seconds. It never stops a
  chat unless the client asks for it.

  A request is {:id :op ...} and its reply {:id :result} or {:id :error}. The ID is nil
  if the request has no valid one. An ID that was used before in this connection does
  not run again. This holds for the latest 10,000 IDs. Nothing is sent again after a
  failure or a new connection.

  :list! takes nothing and returns the summaries of the chats. :open! takes a workspace
  and a chat ID or nil, and returns a summary. Later requests wait for it, so it needs a
  time limit of its own.

  :view! takes a chat, a generation and a cursor. Without a position it returns the
  view immediately. With the current position it waits for a change, at most 20 seconds,
  and returns nil if there is none. An interrupt ends the wait. A failed read reports
  an unavailable owner and ends the watch.

  :act! takes a chat, \"send\", \"stop\", \"close\" or \"answer\", and a map with the :id of the
  request, the :generation that the client saw, and :text or :question and :allow. It
  must refuse another generation than the current one. It returns whether the chat
  accepted the request. An ex-info of these functions has a message for the person. Any
  other error of an action means that its effect is unknown."
  [calls]
  (let [stdout System/out
        in *in*
        requests (Executors/newSingleThreadExecutor (.factory (Thread/ofVirtual)))
        waiting (Semaphore. waiting-limit)
        connection (merge (select-keys calls [:list! :open! :view! :act!])
                          {:out *out* :lock (Object.) :ended? (atom false) :used (LinkedHashSet.)
                           :selection (atom nil) :watches (Executors/newVirtualThreadPerTaskExecutor)})]
    ;; Only protocol messages can go to stdout, whatever Clojure or Java code prints.
    (binding [*out* *err*]
      (System/setOut System/err)
      (try
        (loop []
          (when-let [line (read-line! in)]
            (when-not (and (string? line) (str/blank? line))
              (.acquire waiting)
              (.execute requests (bound-fn [] (try (handle! connection line)
                                                   (finally (.release waiting))))))
            (recur)))
        (finally
          (close! connection requests)
          (System/setOut stdout))))))
