(ns parensail.acp
  "The agent side of the Agent Client Protocol, version 1, as one JSON-RPC
  message on each line. The client shows the work and answers every approval."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [clojure.lang ExceptionInfo]
           [java.io Writer]
           [java.time Instant]
           [java.util.concurrent ExecutorService Executors TimeUnit]))

(defn- fail!
  ([code message] (fail! code message nil))
  ([code message data] (throw (ex-info message {::code code ::data data}))))

(defn- unknown-session! [id]
  (fail! -32002 "Unknown session." {:sessionId id}))

(defn- send! [{:keys [^Writer out]} message]
  (let [line (str (json/write-str (assoc message :jsonrpc "2.0")) "\n")]
    (locking out
      (.write out line)
      (.flush out))))

(defn- reply! [connection id work]
  (send! connection
         (try
           {:id id :result (work)}
           ;; A request without a reply would leave the client waiting.
           (catch Throwable e
             (let [{::keys [code data]} (ex-data e)]
               {:id id :error (cond-> {:code (or code -32603)
                                       :message (or (ex-message e) (.getSimpleName (class e)))}
                                data (assoc :data data))})))))

(defn- ask! [{:keys [pending] :as connection} method params]
  (let [id (str (random-uuid))
        answer (promise)]
    (swap! pending assoc id answer)
    (try
      (send! connection {:id id :method method :params params})
      @answer
      (finally (swap! pending dissoc id)))))

(defn- update! [connection session fields]
  (send! connection {:method "session/update"
                     :params {:sessionId (:id @session) :update fields}}))

;; Clients render text as Markdown. The fence and the visible escapes keep code
;; and output from changing how an approval looks.
(defn- visible [text]
  (str/replace text #"[\p{Cntrl}&&[^\r\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]"
               #(format "\\u%04x" (int (first %)))))

(defn- block [label language text]
  (let [fence (str/join (repeat (transduce (map (comp inc count)) max 3 (re-seq #"`+" text)) "`"))]
    {:type "content"
     :content {:type "text"
               :text (str label ":\n\n" fence language "\n" (visible text) "\n" fence)}}))

(defn- title [label text]
  (let [start (re-find #"\S.{0,99}" text)]
    (visible (str label ": " start (when (not= start (str/trim text)) "…")))))

(defn- host-block [action]
  (block "Host request" "clojure" (pr-str action)))

(defn- current-cell [{:keys [cells cell]}]
  (get cells cell))

(defn- show-cell! [connection session cell status]
  (update! connection session (assoc cell :sessionUpdate "tool_call_update" :status status)))

(defn- message-chunk! [connection session kind text]
  (update! connection session {:sessionUpdate kind :content {:type "text" :text text}}))

(defn- event! [connection session {:keys [type id text code action error?]}]
  (case type
    :user (message-chunk! connection session "user_message_chunk" text)
    :delta (message-chunk! connection session "agent_message_chunk" text)
    :cell (let [cell {;; Some providers use the same call ID again in a later turn.
                      :toolCallId (str (random-uuid))
                      :title (title "Clojure" code) :name "repl" :kind "execute"
                      :rawInput {:code code} :content [(block "Cell" "clojure" code)]}]
            (swap! session #(-> % (assoc :cell id) (assoc-in [:cells id] cell)))
            (update! connection session (assoc cell :sessionUpdate "tool_call" :status "in_progress")))
    :host (when (current-cell @session)
            (let [{:keys [cell]} @session
                  state (swap! session update-in [:cells cell :content] conj (host-block action))]
              (show-cell! connection session (current-cell state) "in_progress")))
    :result (let [cell (get-in @session [:cells id])]
              (swap! session update :cells dissoc id)
              (show-cell! connection session (update cell :content conj (block "Result" "" text))
                          (if error? "failed" "completed")))
    nil))

(defn- approve! [connection session action]
  ;; Without a running cell, such as during setup, there is nothing to show the
  ;; user, so the answer is no.
  (if-let [cell (current-cell @session)]
    (let [request (if (:cell action)
                    cell
                    (-> cell
                        (assoc :title (title "Host request" (pr-str action)) :rawInput action)
                        (update :content conj (host-block action))))
          answer (ask! connection "session/request_permission"
                       {:sessionId (:id @session)
                        :toolCall (assoc request :status "pending")
                        :options [{:optionId "allow-once" :name "Allow once" :kind "allow_once"}
                                  {:optionId "reject-once" :name "Reject" :kind "reject_once"}]})
          {:strs [outcome optionId]} (get answer "outcome")
          allowed? (and (= "selected" outcome) (= "allow-once" optionId))]
      (when (= "cancelled" outcome)
        (swap! session assoc-in [:turn :cancelled?] true)
        (throw (InterruptedException.)))
      (when allowed? (show-cell! connection session cell "in_progress"))
      allowed?)
    false))

;; A turn is claimed on the reader thread, so a cancel that follows its prompt
;; always finds it, even before the work has a thread.
(defn- claim-turn! [session]
  (let [[before] (swap-vals! session update :turn #(or % {:done (promise)}))]
    (when (:turn before) (fail! -32600 "This session is already working on a prompt."))))

(defn- start-turn! [session]
  (locking session
    (when (get-in @session [:turn :cancelled?]) (throw (InterruptedException.)))
    (swap! session assoc-in [:turn :thread] (Thread/currentThread))))

(defn- cancel-turn! [session]
  (locking session
    (when-let [{:keys [^Thread thread]} (:turn @session)]
      (swap! session assoc-in [:turn :cancelled?] true)
      (when thread (.interrupt thread)))
    (when-let [cancel! (:cancel-reviews! @session)] (cancel!))))

(defn- end-turn! [session]
  (locking session
    (let [{:keys [cancelled? done]} (:turn @session)]
      (swap! session assoc :turn nil)
      ;; A cancel that came too late must not interrupt the reply.
      (Thread/interrupted)
      (deliver done true)
      cancelled?)))

(defn- run-turn! [connection session text]
  (let [error (try
                (start-turn! session)
                ((:prompt! @session) text)
                nil
                (catch Throwable e e))
        cancelled? (end-turn! session)
        {:keys [declined cancelled]} (ex-data error)
        [{:keys [cells]}] (swap-vals! session dissoc :cells)]
    (run! #(show-cell! connection session % "failed") (vals cells))
    (cond
      (or cancelled? declined cancelled (instance? InterruptedException error)) {:stopReason "cancelled"}
      error (throw error)
      :else {:stopReason "end_turn"})))

(defn- close-session! [session]
  (let [{:keys [turn close!]} @session]
    (cancel-turn! session)
    (when turn (deref (:done turn) 10000 nil))
    (close!)))

(defn- replay [{:keys [role content tool_calls tool_call_id skipped?]}]
  (case role
    "user" [{:type :user :text content}]
    "assistant" (cond->> (for [{:keys [id function]} tool_calls
                               :let [arguments (:arguments function)
                                     code (try (get (json/read-str arguments) "code")
                                               (catch Exception _ nil))]]
                           ;; History keeps a call with invalid arguments as the model wrote it.
                           {:type :cell :id id :code (if (string? code) code arguments)})
                  (seq content) (cons {:type :delta :text content}))
    "tool" [{:type :result :id tool_call_id :text content :error? skipped?}]))

(defn- open! [{:keys [open-session sessions] :as connection} workspace resume]
  (let [session (atom nil)
        {:keys [id messages pending close!] :as opened}
        (try
          (open-session {:workspace workspace :resume resume
                         :event! #(event! connection session %)
                         :approve #(approve! connection session %)})
          (catch ExceptionInfo e
            (if (:not-found (ex-data e)) (unknown-session! resume) (throw e))))]
    (try
      (reset! session (select-keys opened [:id :prompt! :close! :cancel-reviews!]))
      (run! #(event! connection session %) (mapcat replay messages))
      (when (and resume (string? pending))
        (event! connection session {:type :user :text pending}))
      ;; sessions holds nil after the connection ends.
      (when-not (identical? session (get (swap! sessions #(if (or (nil? %) (contains? % id)) %
                                                              (assoc % id session)))
                                         id))
        (fail! -32600 "The session is already open, or the connection has ended."))
      id
      (catch Throwable e (close!) (throw e)))))

(defn- initialize [{:keys [list-sessions no-history]} {:strs [protocolVersion]}]
  (when-not (integer? protocolVersion) (fail! -32602 "protocolVersion must be an integer."))
  ;; An agent answers a version that it does not support with its latest one.
  {:protocolVersion 1
   :agentInfo {:name "parensail" :title "Parensail" :version "dev"}
   :agentCapabilities {:loadSession (not no-history)
                       :promptCapabilities {:image false :audio false :embeddedContext false}
                       :mcpCapabilities {:http false :sse false}
                       :sessionCapabilities (cond-> {:close {}} list-sessions (assoc :list {}))}
   :authMethods []})

(defn- workspace [{:strs [cwd] :as params}]
  (doseq [field ["mcpServers" "additionalDirectories" "systemPrompt" "configOptions"]]
    (when-not (contains? #{nil []} (get params field))
      (fail! -32602 (str field " from the client is not supported. Use the agent's own configuration."))))
  (when-not (and (string? cwd) (.isAbsolute (io/file cwd)) (.isDirectory (io/file cwd)))
    (fail! -32602 "cwd must be the absolute path of an existing directory."))
  cwd)

(def ^:private page-size 20)

(defn- session-page [list-sessions {:strs [cwd cursor] :as params}]
  (when (and (some? cursor) (not (and (string? cursor) (parse-uuid cursor))))
    (fail! -32602 "Invalid session cursor."))
  (let [path (when (some? cwd) (.getCanonicalPath (io/file (workspace params))))
        entries (list-sessions path)
        ;; Anchor the next page to a saved ID, not a shifting numeric offset.
        start (if cursor
                (if-let [tail (seq (drop-while #(not= cursor (:id %)) entries))]
                  (rest tail)
                  (fail! -32602 "Invalid session cursor."))
                entries)
        page (take page-size start)
        fallback (or path (System/getProperty "parensail.workspace") (System/getProperty "user.dir"))]
    (cond-> {:sessions (mapv (fn [{:keys [id cwd title updated-at]}]
                               {:sessionId id :cwd (or cwd fallback) :title title
                                :updatedAt (str (Instant/ofEpochMilli updated-at))})
                             page)}
      (seq (drop page-size start)) (assoc :nextCursor (:id (last page))))))

(defn- content-text [{:strs [type text name uri]}]
  (case type
    "text" (when (string? text) text)
    "resource_link" (when (and (string? name) (string? uri)) (str "[" name "](" uri ")"))
    nil))

(defn- prompt-text [{:strs [prompt]}]
  (let [texts (when (vector? prompt) (map content-text prompt))]
    (when (or (some nil? texts) (str/blank? (str/join texts)))
      (fail! -32602 "prompt must have text, in text and resource_link blocks only."))
    (str/join "\n" texts)))

(defn- prepare
  "Checks a request on the reader thread. Returns a function for the rest of the
  work, which can block, that returns the result."
  [{:keys [sessions initialized? list-sessions] :as connection} method {:strs [sessionId] :as params}]
  (when-not (or @initialized? (= "initialize" method)) (fail! -32600 "Call initialize first."))
  (when-not (or (nil? params) (map? params)) (fail! -32602 "params must be an object."))
  (case method
    "initialize" (let [result (initialize connection params)]
                   (vreset! initialized? true)
                   (constantly result))
    "session/list" (if list-sessions
                     #(session-page list-sessions params)
                     (fail! -32601 "Unknown method: session/list"))
    "session/new" (let [cwd (workspace params)]
                    (fn [] {:sessionId (open! connection cwd nil)}))
    "session/load" (if (:no-history connection)
                     (fail! -32601 "Session history is disabled.")
                     (let [cwd (workspace params)]
                       (when-not (and (string? sessionId) (parse-uuid sessionId))
                         (unknown-session! sessionId))
                       (fn [] (open! connection cwd sessionId) {})))
    "session/prompt" (let [session (or (get @sessions sessionId) (unknown-session! sessionId))
                           text (prompt-text params)]
                       (claim-turn! session)
                       #(run-turn! connection session text))
    "session/close" (let [[open] (swap-vals! sessions dissoc sessionId)]
                      (fn [] (some-> (get open sessionId) close-session!) {}))
    (fail! -32601 (str "Unknown method: " method))))

(defn- execute! [{:keys [^ExecutorService executor]} work]
  (.execute executor (bound-fn* work)))

(defn- receive! [{:keys [sessions pending] :as connection} line]
  (let [message (try (json/read-str line :extra-data-fn json/on-extra-throw)
                     (catch Exception _ ::invalid))
        {:strs [jsonrpc id method params result]} (when (map? message) message)
        id? (or (nil? id) (string? id) (integer? id))]
    (cond
      (= ::invalid message)
      (reply! connection nil #(fail! -32700 "Expected one JSON message on each line."))

      (not (and (= "2.0" jsonrpc) id?
                (or (string? method) (contains? message "result") (contains? message "error"))))
      (reply! connection (when id? id) #(fail! -32600 "Expected a JSON-RPC 2.0 message."))

      ;; An error reply has no result, which never counts as an approval.
      (nil? method) (some-> (get @pending id) (deliver result))

      (contains? message "id")
      (let [work (try (prepare connection method params)
                      (catch ExceptionInfo e #(throw e)))]
        (execute! connection #(reply! connection id work)))

      (= "session/cancel" method)
      (some-> (get @sessions (get params "sessionId")) cancel-turn!))))

(defn serve!
  "Serves one client on *in* and *out* until *in* ends. Then cancels all work,
  closes all sessions, and returns within 30 seconds.

  open-session takes {:workspace :resume :event! :approve}. :resume is a session
  ID or nil. It returns {:id :messages :prompt! :close!} with optional :pending,
  a user prompt saved before the first tool checkpoint, or throws ex-info with
  :not-found in its data for an unknown ID.

  :list-sessions takes a canonical workspace path or nil and returns saved sessions
  with :id, :title, :updated-at (millis) and optional :cwd. :no-history disables
  both listing and loading.

  Each :prompt! runs on its own thread, and a cancel interrupts that thread.
  :event! takes {:type :delta :text}, {:type :cell :id :code}, {:type :host
  :action} for a host action that starts, and {:type :result :id :text :error?}.
  It ignores other types. :approve blocks until the client allows or rejects an
  action of the latest cell. It throws InterruptedException after a cancel."
  [open-session & {:keys [list-sessions no-history]}]
  (let [^ExecutorService executor (Executors/newVirtualThreadPerTaskExecutor)
        stdout System/out
        sessions (atom {})
        connection {:out *out* :open-session open-session
                    :no-history no-history :list-sessions (when-not no-history list-sessions)
                    :executor executor
                    :sessions sessions :pending (atom {}) :initialized? (volatile! false)}]
     ;; Only protocol messages can go to stdout, whatever Clojure or Java code prints.
    (binding [*out* *err*]
      (System/setOut System/err)
      (try
        (loop []
          (when-let [line (read-line)]
            (when-not (str/blank? line) (receive! connection line))
            (recur)))
        (finally
          (doseq [session (vals (first (reset-vals! sessions nil)))]
            (execute! connection #(close-session! session)))
          (.shutdown executor)
          (.awaitTermination executor 30 TimeUnit/SECONDS)
          (System/setOut stdout))))))
