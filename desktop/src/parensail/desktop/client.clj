(ns parensail.desktop.client
  "The connection of the desktop app to its bridge, and the state that the app shows.
  The bridge is a program of our own that speaks JSON Lines on its standard input and
  output. This namespace knows nothing about the user interface.

  Every change is a pure function of a private model. The model collects effects for the
  bridge, and the public state is what `shown` takes from it. Only the operator's actions
  reach a chat. After a lost connection nothing is sent again."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.io BufferedReader InputStreamReader OutputStream]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.charset StandardCharsets]
           [java.util List]
           [java.util.concurrent CompletableFuture LinkedBlockingQueue TimeUnit]))

(def ^:private request-limit-ms
  "After this time without a reply, the operator learns that the outcome is unknown."
  60000)

(def ^:private exit-limit-ms
  "How long a bridge can take to end after its input has closed, before it gets a signal."
  2000)

(def ^:private line-limit
  "The most characters in one message. A view holds a whole transcript."
  (* 32 1024 1024))

;; What the bridge sends is data of another process, so its shape is checked once here.

(defn- maybe [check value]
  (or (nil? value) (check value)))

(defn- strings? [m ks]
  (and (map? m) (every? #(string? (get m %)) ks)))

(defn- summary? [{:keys [model jobs quietSeconds] :as summary}]
  (and (strings? summary [:id :workspace :title :state])
       (maybe string? model) (maybe integer? jobs) (maybe integer? quietSeconds)))

(defn- view? [{:keys [cursor messages question activity meter running] :as view}]
  (and (summary? view)
       (string? (:generation view))
       (integer? cursor)
       (vector? messages) (every? #(strings? % [:role :text :id]) messages)
       (maybe #(and (strings? % [:id :text]) (maybe string? (:folder %))) question)
       (maybe #(and (vector? %) (every? (fn [item] (strings? item [:id :label :state])) %)) activity)
       (maybe #(and (map? %) (every? (partial maybe number?) (vals %))) meter)
       (maybe string? running)))

(def ^:private summary-keys
  [:id :workspace :title :state :model :jobs :quietSeconds :attachable :closable])

(defn- initial [host]
  {:host host
   :closed? false
   :connection nil     ; number of the current connection, also while it starts
   :connected? false   ; whether the bridge has answered
   :connections 0
   :chats []
   :selected nil
   :selection 0        ; counts the changes of :selected
   :view nil
   :position nil       ; [generation cursor] of the last view from this connection
   :retired #{}        ; generations that another one has replaced
   :drafts {}          ; chat ID, or nil without a chat, to text
   :filter ""
   :errors {}          ; [chat kind] to text, where nil is the chat of a general error
   :requests {}        ; ID to a request without a reply
   :latest {}          ; operation to the ID of its last request
   :effects []})

(defn- draft [{:keys [drafts selected]}]
  (get drafts selected ""))

(def ^:private mutations #{"send" "stop" "answer" "open" "close"})

(defn- shown
  "The public state. An error of a chat shows only while that chat is selected."
  [{:keys [host chats selected view errors requests connection connected?] :as m}]
  {:connected connected?
   :host host
   :chats chats
   :selected selected
   :view view
   :draft (draft m)
   :filter (:filter m)
   :details? (boolean (:details? m))
   :error (->> (concat (for [kind [:connection :list :open]] [nil kind])
                       (for [kind [:watch :doubt :send :stop :answer :close]] [selected kind]))
               (keep errors)
               (str/join " ")
               not-empty)
   :pending (boolean (or (and connection (not connected?))
                         (some (fn [{:keys [op chat late?]}]
                                 (and (mutations op) (not late?) (or (= "open" op) (= selected chat))))
                               (vals requests))))})

(defn- fail [m chat kind text]
  (assoc-in m [:errors [chat kind]] text))

(defn- clear [m chat & kinds]
  (update m :errors #(apply dissoc % (map (partial vector chat) kinds))))

(defn- effect [m & parts]
  (update m :effects conj (vec parts)))

(defn- ask
  "Sends one request. Its fields stay in the model until the reply."
  [{:keys [connection selection] :as m} op fields]
  (let [id (str (random-uuid))]
    (-> m
        (assoc-in [:latest op] id)
        (assoc-in [:requests id] (assoc fields :op op :selection selection))
        (effect :write connection (assoc fields :id id :op op)))))

(defn- watch [{:keys [connection selected] :as m}]
  (if (and connection selected)
    (ask m "watch" {:chat selected})
    m))

(defn- refresh [m]
  (-> m (ask "list" {}) watch))

(defn- unsure
  "Records that a request may have had an effect. Only the operator can repeat it."
  [{:keys [host] :as m} {:keys [op chat]}]
  (case op
    "send" (fail m chat :doubt "It is unknown whether the message arrived. Check the chat before you send the draft again.")
    "stop" (fail m chat :stop "It is unknown whether the chat stopped. Refresh to see its state.")
    "answer" (fail m chat :answer "It is unknown whether the answer arrived. Refresh to see whether the question is still open.")
    "open" (fail m nil :open "It is unknown whether the chat opened. Refresh the list before you open it again.")
    "close" (fail m chat :close "The owner did not confirm closing the chat. Refresh before you try again.")
    "list" (fail m nil :list (str host " did not send a list of chats that this app can read. Refresh or reconnect."))
    "watch" (fail m chat :watch (str host " did not send a view of this chat that this app can read. Refresh or reconnect."))
    m))

(defn- disconnect
  "Gives up the connection, but not the hosts behind it. The last view and every draft
  stay. text tells why, or is nil if the operator wanted it."
  [{:keys [connection requests] :as m} text]
  (if connection
    (-> (reduce unsure m (filter #(and (mutations (:op %)) (not (:late? %))) (vals requests)))
        (assoc :connection nil :connected? false :requests {} :latest {} :position nil :retired #{})
        (cond-> text (fail nil :connection text))
        (effect :shut connection))
    m))

(defn- connect [{:keys [connections] :as m}]
  (let [n (inc connections)]
    (-> m
        (clear nil :connection :list :open)
        (disconnect nil)
        (assoc :connection n :connections n)
        (effect :connect n)
        refresh)))

(defn- select [{:keys [connection selected drafts] :as m} chat]
  (if (= chat selected)
    (watch m)
    (-> m
        (cond-> (and connection selected) (ask "unwatch" {:chat selected}))
        (assoc :selected chat :view nil :position nil)
        (update :selection inc)
        ;; Text that was written before there was a chat belongs to the first one.
        (cond-> (and (nil? selected) (str/blank? (get drafts chat)) (not (str/blank? (get drafts nil))))
          (assoc :drafts (-> drafts (dissoc nil) (assoc chat (get drafts nil)))))
        (clear nil :open)
        watch)))

(defn- write-draft [{:keys [selected] :as m} text]
  (if (= text (draft m))
    m
    (-> m (assoc-in [:drafts selected] text) (clear selected :doubt :send))))

(defn- waits?
  "Whether the same action already waits for its reply, for example after a double click."
  [{:keys [requests]} op fields]
  (let [target #(select-keys % [:chat :question :workspace])]
    (some #(and (= op (:op %)) (not (:late? %)) (= (target fields) (target %))) (vals requests))))

(defn- mutate
  "Sends an action on the selected chat to the owner that the operator sees."
  [{:keys [host selected connected? position] :as m} op fields]
  (let [kind (keyword op)
        fields (assoc fields :chat selected)]
    (cond
      (nil? selected) (fail m nil :open "Select or open a chat first.")
      (not connected?) (fail m selected kind (str "Nothing was sent, because " host " is not connected. Reconnect, then try again."))
      (nil? position) (fail m selected kind "Nothing was sent, because the chat has not loaded. Wait for it or refresh, then try again.")
      (and (= "close" op) (not (get-in m [:view :closable]))) (fail m selected kind "Only a chat opened by the desktop can be closed here.")
      (waits? m op fields) m
      :else (-> m
                (clear selected kind)
                (cond-> (= "send" op) (clear selected :doubt))
                (ask op (assoc fields :generation (first position)))))))

(defn- answer [{:keys [selected view] :as m} {:keys [chat question allow]}]
  (if (and (= chat selected) (= question (get-in view [:question :id])))
    (mutate m "answer" {:question question :allow allow})
    (fail m selected :answer "Nothing was sent, because this question is no longer open.")))

(defn- open [{:keys [host connected?] :as m} {:keys [workspace chat]}]
  (let [fields (cond-> {:workspace workspace} chat (assoc :chat chat))]
    (cond
      (not connected?) (fail m nil :open (str "No chat was opened, because " host " is not connected. Reconnect, then try again."))
      (waits? m "open" fields) m
      :else (-> m (clear nil :open) (ask "open" fields)))))

(defn- with-summary [m {:keys [id] :as summary}]
  (let [summary (select-keys summary summary-keys)]
    (update m :chats (fn [chats]
                       (if (some #(= id (:id %)) chats)
                         (mapv #(if (= id (:id %)) (merge % summary) %) chats)
                         (conj chats summary))))))

(defn- show
  "Replaces the view, unless it is older than the one that shows. Updates of an owner that
  another one has replaced are old too. The reply to a watch tells who the owner is."
  [{:keys [position] :as m} {:keys [generation cursor] :as view} update?]
  (let [[current reached] position]
    (if (if (= generation current)
          (< cursor reached)
          (and update? (contains? (:retired m) generation)))
      m
      (-> m
          (assoc :view view :position [generation cursor])
          (update :retired #(cond-> (disj % generation)
                              (and current (not= current generation)) (conj current)))
          (with-summary view)))))

(defn- accepted [{:keys [selected selection drafts] :as m} {:keys [op chat text] :as request} result]
  (case op
    "list" (if (and (vector? result) (every? summary? result))
             (-> m (assoc :chats result) (clear nil :list))
             (unsure m request))
    "watch" (cond
              (not= chat selected) m
              ;; The view shows what became of an earlier stop or answer.
              (and (view? result) (= chat (:id result))) (-> m (clear chat :watch :stop :answer :close) (show result false))
              :else (unsure m request))
    "open" (if (summary? result)
             (-> m
                 (clear nil :open)
                 (with-summary result)
                 ;; The operator may have gone to another chat since.
                 (cond-> (= selection (:selection request)) (select (:id result)))
                 ;; A list that is under way can be from before the chat opened.
                 (ask "list" {}))
             (unsure m request))
    "send" (if (true? result)
             (-> m
                 (clear chat :send :doubt)
                 ;; What the operator has written since then is a new draft.
                 (cond-> (= text (get drafts chat)) (update :drafts dissoc chat)))
             (unsure m request))
    "stop" (if (true? result) (clear m chat :stop) (unsure m request))
    "close" (case result
              true (-> m
                       (clear chat :watch :close)
                       (cond-> (and (= selected chat) (= selection (:selection request))) (select nil))
                       (ask "list" {}))
              false (fail m chat :close "This chat is still active. Nothing was stopped.")
              (unsure m request))
    "answer" (case result
               true (clear m chat :answer)
               false (fail m chat :answer "The answer had no effect, because the question was no longer open.")
               (unsure m request))
    m))

(defn- refused [m {:keys [op chat]} error]
  (let [text #(str % " " (subs error 0 (min 300 (count error))))]
    (case op
      "list" (fail m nil :list (text "The list of chats failed:"))
      "watch" (fail m chat :watch (text "The view of this chat failed:"))
      "open" (fail m nil :open (text "Opening the chat failed:"))
      "send" (-> m (clear chat :doubt) (fail chat :send (text "The message failed:")))
      "stop" (fail m chat :stop (text "Stopping the chat failed:"))
      "close" (fail m chat :close (text "Closing the chat failed:"))
      "answer" (fail m chat :answer (text "The answer failed:"))
      m)))

(defn- reply [m {:keys [id result error]}]
  (if-let [{:keys [op] :as request} (get-in m [:requests id])]
    (let [m (-> m (update :requests dissoc id) (assoc :connected? true))]
      (cond
        ;; A newer request asks for the same, so this reply can only be older.
        (and (#{"list" "watch"} op) (not= id (get-in m [:latest op]))) m
        (string? error) (refused m request error)
        (some? error) (unsure m request)
        :else (accepted m request result)))
    m))

(defn- updated [{:keys [selected] :as m} {:keys [chat view] :as message}]
  (let [view (when (map? view) (merge view (select-keys message [:generation :cursor])))]
    (cond
      (not= chat selected) m
      (and (view? view) (= chat (:id view))) (show m view true)
      :else (unsure m {:op "watch" :chat chat}))))

(defn- receive [{:keys [connection] :as m} from {:keys [event id] :as message}]
  (cond
    (not= from connection) m
    (= "update" event) (updated m message)
    (and (= "unavailable" event) (= (:selected m) (:chat message))
         (= (first (:position m)) (:generation message)))
    (-> m (assoc :position nil) (assoc-in [:view :stale] true)
        (fail (:chat message) :watch "This view is out of date. Refresh to find the current owner."))
    (string? id) (reply m message)
    :else m))

(defn- lost [{:keys [host connection connected?] :as m} from reason]
  (if (= from connection)
    (disconnect m (or reason
                      (if connected?
                        (str "The connection to " host " ended. Reconnect to go on.")
                        (str host " did not connect. Check that you can reach it, then reconnect."))))
    m))

(defn- overdue [{:keys [host connected?] :as m} id]
  (let [{:keys [op late?] :as request} (get-in m [:requests id])]
    (cond
      (or (nil? request) late?) m
      (not connected?) (disconnect m (str host " did not answer. Check that you can reach it, then reconnect."))
      ;; A late reply still counts, so the request stays.
      :else (cond-> (assoc-in m [:requests id :late?] true)
              (or (mutations op) (= id (get-in m [:latest op]))) (unsure request)))))

(defn- absolute?
  "Whether a path is absolute on the host, which can run another system than this app."
  [path]
  (and (string? path) (some? (re-find #"^(/|[A-Za-z]:[\\/]|\\\\)" path))))

(defn- check! [{:keys [type chat workspace text question allow]}]
  (when-not (case type
              :select (maybe string? chat)
              :open (and (absolute? workspace) (maybe string? chat))
              (:draft :filter) (string? text)
              :answer (and (string? chat) (string? question) (boolean? allow))
              (:send :stop :close :refresh :reconnect :detach :quit :toggle-details) true
              false)
    ;; The values can be private, so the error names only the type.
    (throw (ex-info (str "This is not a complete action of the desktop client: " (when (keyword? type) type)) {}))))

(defn- act [{:keys [closed? connection connected? host] :as m} {:keys [type chat text] :as action}]
  (if closed?
    m
    (case type
      :select (select m chat)
      :open (open m action)
      :draft (write-draft m text)
      :filter (assoc m :filter text)
      :toggle-details (update m :details? not)
      :send (if (str/blank? (draft m)) m (mutate m "send" {:text (draft m)}))
      :stop (mutate m "stop" {})
      :close (mutate m "close" {})
      :answer (answer m action)
      :refresh (cond
                 connected? (refresh m)
                 connection m
                 :else (fail m nil :connection (str host " is not connected. Reconnect to refresh.")))
      :reconnect (connect m)
      :detach (-> m (disconnect nil) (clear nil :connection)))))

;; From here on: the bridge process.

(defn- spawn! [f]
  (Thread/startVirtualThread f))

(defn- later! [ms f]
  (.execute (CompletableFuture/delayedExecutor ms TimeUnit/MILLISECONDS) f))

(defn- read-line!
  "The next complete line, or nil at the end. A line that was cut off is no message."
  [^BufferedReader in]
  (let [line (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond
          (= -1 c) nil
          (= 10 c) (str line)
          (= line-limit (.length line)) (throw (ex-info "The bridge sent a message that is too long." {}))
          :else (do (.append line (char c)) (recur)))))))

(defn- parse [line]
  (let [message (json/read-str line :key-fn keyword :extra-data-fn json/on-extra-throw)]
    (when-not (map? message) (throw (ex-info "The bridge sent a message that is not an object." {})))
    message))

(defn- read-all!
  "Hands over every message until the output ends. Completes ended with nil then, or with
  true if the output is not what a bridge writes."
  [^Process proc receive! ^CompletableFuture ended]
  (try
    ;; This decoder reports invalid UTF-8, and one from a charset would replace it.
    (with-open [in (BufferedReader. (InputStreamReader. (.getInputStream proc) (.newDecoder StandardCharsets/UTF_8)))]
      (loop []
        (when-let [line (read-line! in)]
          (receive! (parse line))
          (recur))))
    (.complete ended nil)
    ;; Deep nesting ends in an error, not in an exception.
    (catch Throwable _ (.complete ended true))))

(defn- write-all!
  "Writes messages in their order until ::end, then closes the input of the bridge."
  [^Process proc ^LinkedBlockingQueue queue]
  (with-open [^OutputStream out (.getOutputStream proc)]
    (loop []
      (let [message (.take queue)]
        (when-not (= ::end message)
          (.write out (.getBytes (str (json/write-str message) "\n") StandardCharsets/UTF_8))
          (.flush out)
          (recur))))))

(defn- exited? [^Process proc ms]
  (.waitFor proc ms TimeUnit/MILLISECONDS))

(defn- end!
  "Ends the bridge and nothing that it started, because a chat outlives this app."
  [^Process proc]
  (or (exited? proc exit-limit-ms)
      (do (.destroy proc) (exited? proc 1000))
      (do (.destroyForcibly proc) (exited? proc 1000))))

(defn- run-bridge!
  "Runs one bridge from its start to its end. lost! receives the reason, or nil."
  [argv host {:keys [^LinkedBlockingQueue queue ^CompletableFuture stop ^CompletableFuture gone]} receive! lost!]
  (try
    (if-let [^Process proc (try
                             (.start (doto (ProcessBuilder. ^List argv)
                                       ;; Its diagnostics can be private, and nobody reads them.
                                       (.redirectError ProcessBuilder$Redirect/DISCARD)))
                             (catch Exception _ nil))]
      (try
        (let [ended (CompletableFuture.)
              ;; The last replies can still be in the pipe. But a program that the bridge
              ;; started can hold the pipe open, and then the output never ends.
              ending! #(.completeOnTimeout ended nil 1 TimeUnit/SECONDS)]
          (.thenAccept ended (fn [unreadable?]
                               (lost! (when unreadable?
                                        (str host " sent data that this app cannot read. Check that both have the same version, then reconnect.")))))
          (.thenRun (.onExit proc) ending!)
          (spawn! #(read-all! proc receive! ended))
          (spawn! #(try (write-all! proc queue) (catch java.io.IOException _ (ending!))))
          (.join stop))
        (finally
          (.put queue ::end)
          (end! proc)))
      (lost! (str "The program " (first argv) " for " host " did not start. Check that it is installed, then reconnect.")))
    (finally (.complete gone nil))))

(defn open!
  "Starts the program argv, a vector of exact words, as the bridge to host-label and
  connects to it. Returns at once with:

  :state      An atom with :connected, :host, :chats, :selected, :view, :draft, :filter, :details?,
              :error and :pending. Only read it. :pending is true while the bridge connects,
              a chat opens, or an action on the selected chat waits for its reply. A stop is
              possible during it. After a lost connection the last view stays.
  :dispatch!  Takes one action of the operator, a map with :type. It never waits for the
              bridge, and the state has changed when it returns. Watches of the state run on
              the thread of the change, so they must not wait. :select with a nil :chat
              selects none. :detach ends the connection, and the chats go on.
  :close!     Ends the bridge, but no chat. Returns at once with a CompletableFuture that
              completes when the bridge has ended, after a few seconds at most.

  :quit closes the client, and then calls on-quit! once on a virtual thread."
  [argv host-label on-quit!]
  (when-not (and (vector? argv) (seq argv) (every? string? argv))
    (throw (ex-info "The bridge needs a vector with the words of its command." {})))
  (let [model (atom (initial host-label))
        state (atom (shown @model))
        links (atom {})
        quit? (atom false)
        lock (Object.)]
    (letfn [(change! [f & args]
              ;; Effects go out in the order of the changes, and none of them waits.
              (locking lock
                (let [{:keys [effects] :as m} (apply f @model args)]
                  (reset! model (assoc m :effects []))
                  (run! perform! effects)
                  (swap! state merge (shown m))
                  nil)))
            (perform! [[kind n message]]
              (case kind
                :connect (let [link {:queue (LinkedBlockingQueue.) :stop (CompletableFuture.) :gone (CompletableFuture.)}]
                           (swap! links assoc n link)
                           (.thenRun ^CompletableFuture (:gone link) #(swap! links dissoc n))
                           (spawn! #(run-bridge! argv host-label link
                                                 (partial change! receive* n)
                                                 (partial change! lost n))))
                :write (do (.put ^LinkedBlockingQueue (get-in @links [n :queue]) message)
                           (later! request-limit-ms #(change! overdue (:id message))))
                :shut (some-> ^CompletableFuture (get-in @links [n :stop]) (.complete nil))))
            (receive* [m n message] (receive m n message))
            (close! []
              (change! #(-> % (disconnect nil) (assoc :closed? true)))
              (CompletableFuture/allOf (into-array CompletableFuture (map :gone (vals @links)))))]
      (change! connect)
      {:state state
       :close! close!
       :dispatch! (fn [action]
                    (check! action)
                    (if (= :quit (:type action))
                      (let [^CompletableFuture gone (close!)]
                        (when (compare-and-set! quit? false true)
                          (spawn! #(do (.join gone) (on-quit!)))))
                      (change! act action))
                    nil)})))
