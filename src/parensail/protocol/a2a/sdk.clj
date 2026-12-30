(ns parensail.protocol.a2a.sdk
  "The Agent2Agent protocol 1.0 by its official Java SDK: the server with its tasks, and
  the client. Loaded with the first message, so that a chat without messages does not pay
  for it."
  (:require [clojure.string :as str]
            [parensail.session.ledger :as ledger])
  (:import [com.google.gson JsonSyntaxException]
           [java.io IOException]
           [java.net.http HttpClient HttpClient$Version]
           [java.time Duration]
           [java.util List Map]
           [java.util.concurrent Executor Flow$Publisher TimeUnit]
           [java.util.function Consumer]
           [org.a2aproject.sdk.client.http JdkA2AHttpClient]
           [org.a2aproject.sdk.client.transport.jsonrpc JSONRPCTransport]
           [org.a2aproject.sdk.client.transport.spi.interceptors ClientCallContext]
           [org.a2aproject.sdk.grpc.utils JSONRPCUtils ProtoUtils$ToProto]
           [org.a2aproject.sdk.jsonrpc.common.json IdJsonMappingException InvalidParamsJsonMappingException JsonMappingException
            JsonProcessingException JsonUtil MethodNotFoundJsonMappingException]
           [org.a2aproject.sdk.jsonrpc.common.wrappers A2ARequest A2AResponse CancelTaskRequest CreateTaskPushNotificationConfigRequest
            DeleteTaskPushNotificationConfigRequest GetExtendedAgentCardRequest GetTaskPushNotificationConfigRequest GetTaskRequest
            ListTaskPushNotificationConfigsRequest ListTasksRequest ListTasksResponse SendMessageRequest SendMessageResponse
            SendStreamingMessageRequest SubscribeToTaskRequest]
           [org.a2aproject.sdk.server ServerCallContext]
           [org.a2aproject.sdk.server.agentexecution AgentExecutor RequestContext$Builder]
           [org.a2aproject.sdk.server.auth AuthenticatedUser TaskAuthorizationProvider]
           [org.a2aproject.sdk.server.events InMemoryQueueManager MainEventBus MainEventBusProcessor]
           [org.a2aproject.sdk.server.requesthandlers DefaultRequestHandler]
           [org.a2aproject.sdk.server.tasks AgentEmitter InMemoryTaskStore PushNotificationSender TaskStateProvider TaskStore]
           [org.a2aproject.sdk.server.util.sse SseFormatter]
           [org.a2aproject.sdk.spec A2AClientException A2AClientHTTPError A2AError AgentCapabilities AgentCard AgentInterface AgentSkill Artifact
            CancelTaskParams ContentTypeNotSupportedError HTTPAuthSecurityScheme InvalidParamsError InvalidRequestError JSONParseError
            ListTasksParams Message Message$Role MessageSendConfiguration MessageSendParams MethodNotFoundError
            SecurityRequirement Task TaskArtifactUpdateEvent TaskIdParams TaskNotFoundError TaskQueryParams TaskState TaskStatus
            TaskStatusUpdateEvent TextPart]
           [org.a2aproject.sdk.transport.jsonrpc.handler JSONRPCHandler]))

;; The SDK looks for its HTTP server on the class path. Ours is in parensail.protocol.a2a.
(System/setProperty "org.a2aproject.sdk.transport.jsonrpc.skipValidation" "true")

;; Text on the wire

(defn- text-message ^Message [id role text task-id context-id metadata]
  (-> (Message/builder) (.messageId id) (.role role) (.parts (List/of (TextPart. text)))
      (.taskId task-id) (.contextId context-id) (.metadata metadata) .build))

(defn- text-of [parts]
  (when-not (every? #(instance? TextPart %) parts)
    (throw (ContentTypeNotSupportedError. nil "This agent reads only text parts." nil)))
  (let [text (str/join "\n\n" (map TextPart/.text parts))]
    (when (str/blank? text) (throw (InvalidParamsError. "The message is empty.")))
    text))

;; Server

(defn- store
  "The tasks of a chat, which a restart keeps."
  ^TaskStore [ledger]
  (let [tasks (InMemoryTaskStore.)]
    (doseq [json (vals (ledger/entries ledger :tasks))] (.save tasks (JsonUtil/fromJson json Task) false))
    (reify
      TaskStore
      (save [_ task replicated?]
        (ledger/put! ledger :tasks (.id task) (JsonUtil/toJson task))
        (.save tasks task replicated?))
      (get [_ id] (.get tasks id))
      (delete [_ id] (.delete tasks id))
      (list [_ params context] (.list tasks params context))
      (listAuthorized [_ params context provider] (.listAuthorized tasks params context provider))
      TaskStateProvider
      (isTaskActive [_ id] (.isTaskActive tasks id))
      (isTaskFinalized [_ id] (.isTaskFinalized tasks id)))))

(defn- caller-of [^Task task] (some-> task .metadata (get "parensail/caller")))

(defn- owners
  "A caller is known by its token, and sees only its own tasks."
  ^TaskAuthorizationProvider [^TaskStore store]
  (let [own? (fn [^ServerCallContext context id] (= (.getUsername (.getUser context)) (caller-of (.get store id))))]
    (reify TaskAuthorizationProvider
      ;; The list itself has no ID. Each task in it is checked.
      (checkRead [_ context id _] (or (= "" id) (own? context id)))
      (checkWrite [_ context id _] (own? context id))
      (checkCreate [_ _ _] true)
      ;; The first event of a task has its caller.
      (isTaskRecorded [_ _] true)
      (recordOwnership [_ _ _ _]))))

(defn- said "A text of the agent about a task." ^Message [^AgentEmitter emitter text]
  (text-message (str (random-uuid)) Message$Role/ROLE_AGENT text (.getTaskId emitter) (.getContextId emitter) nil))

(defn- end-task! [^AgentEmitter emitter outcome text]
  (let [said (said emitter text)]
    (case outcome
      :completed (do (.addArtifact emitter (List/of (TextPart. text)) "answer" "Answer" nil) (.complete emitter))
      :asked (.requiresInput emitter said)
      :failed (.fail emitter said)
      :canceled (.cancel emitter said))))

(defn- incoming
  "A message of another agent as data."
  [^Message message]
  (let [{chain "parensail/chain" kind "parensail/kind"} (.metadata message)]
    {:id (.taskId message) :context (.contextId message) :text (text-of (.parts message)) :kind kind :chain (if chain (long chain) 1)}))

(defn- agent-executor
  "The chat as the agent of the SDK."
  ^AgentExecutor [{:keys [refusal accept! open? withdraw!]}]
  (reify AgentExecutor
    (execute [_ context emitter]
      (let [task (.getTask context)
            caller (.getUsername (.getUser (.getCallContext context)))
            status! (fn [status] (.emitEvent emitter (TaskStatusUpdateEvent. (.getTaskId context) status (.getContextId context) {"parensail/caller" caller})))]
        (if (open? (.getTaskId context))
          ;; It has joined the history of a task that the chat works on.
          (status! (.status task))
          (let [message (assoc (incoming (.getMessage context)) :caller caller :reply? (some? task))]
            ;; The first event is what the sender gets back, so a refusal must be that.
            (if-let [reason (refusal message)]
              (status! (TaskStatus. TaskState/TASK_STATE_REJECTED (said emitter reason) nil))
              (do (status! (TaskStatus. TaskState/TASK_STATE_SUBMITTED))
                  (let [end (accept! message)]
                    (if (string? end)
                      (end-task! emitter :completed end)
                      ;; A stream of the SDK lasts as long as this. When the chat closes, the
                      ;; task stays open for its next start.
                      (try @end (catch InterruptedException _))))))))))
    (cancel [_ context emitter]
      ;; Only the person stops a turn. One that has begun goes on, but nobody gets its
      ;; answer. To refuse would end the task as failed in the SDK.
      (withdraw! (.getTaskId context))
      (end-task! emitter :canceled "Canceled by its sender."))))

(defn- card
  "Anyone on this computer can read the card, so it says nothing about the chat."
  ^AgentCard [url]
  (-> (AgentCard/builder)
      (.name "Parensail") (.version "dev")
      (.description "A coding agent in an open terminal chat. It works on one message at a time.")
      (.supportedInterfaces [(AgentInterface. "JSONRPC" url)])
      (.capabilities (-> (AgentCapabilities/builder) (.streaming true) .build))
      (.securitySchemes {"token" (HTTPAuthSecurityScheme. nil "Bearer" nil)})
      (.securityRequirements [(SecurityRequirement. {"token" []})])
      (.defaultInputModes ["text/plain"]) (.defaultOutputModes ["text/plain"])
      (.skills [(-> (AgentSkill/builder) (.id "chat") (.name "Message the chat") (.tags ["coding"])
                    (.inputModes ["text/plain"]) (.outputModes ["text/plain"])
                    (.description "Sends text to the agent and returns its answer as text.") .build)])
      .build))

(defn card-text [url] (JsonUtil/toJson (card url)))

(defn server
  "The server of one chat. Its :refusal says why it does not take a message, or nil. Its
  :accept! takes one, and returns the answer or a promise of the end. :open? tells whether the chat works on a task, and :withdraw! says
  that its sender has canceled it."
  [url ^Executor executor ledger chat]
  (let [store (store ledger)
        bus (MainEventBus.)
        queues (InMemoryQueueManager. store bus)
        ;; The thread that the SDK starts for this has no public way to end.
        processor (proxy [MainEventBusProcessor] [bus store PushNotificationSender/NOOP queues]
                    (start [] (.execute executor this)))
        handler (-> (DefaultRequestHandler/builder) (.agentExecutor (agent-executor chat)) (.taskStore store) (.queueManager queues)
                    (.mainEventBusProcessor processor) (.executor executor) (.eventConsumerExecutor executor)
                    (.authorizationProvider (owners store)) (.pushNotificationsEnabled false)
                    ;; Who waits for an answer hears of a question at once.
                    (.agentCompletionTimeoutSeconds 0) .build)]
    {:handler (JSONRPCHandler. (card url) handler executor) :store store :queues queues}))

(defn- with-emitter!
  "Calls f with what tells the followers of a task about it, and waits until that is saved.
  An interrupt of a turn does not lose its end."
  [{:keys [^InMemoryQueueManager queues]} {:keys [id context]} f]
  (let [interrupted? (Thread/interrupted)]
    (try (with-open [queue (.createOrTap queues id)]
           (f (AgentEmitter. (-> (RequestContext$Builder.) (.setTaskId id) (.setContextId context) .build) queue))
           (.awaitDrained queue 5 TimeUnit/SECONDS))
         (finally (when interrupted? (.interrupt (Thread/currentThread)))))))

(defn start! "A turn works on the message now." [server message] (with-emitter! server message AgentEmitter/.startWork))

(defn end!
  "Ends the task of a message as :completed, :failed, :canceled or :asked, with a text."
  [server message outcome text]
  (with-emitter! server message #(end-task! % outcome text)))

(defn- tasks "Oldest first." [^TaskStore store]
  (reverse (.tasks (.list store (-> (ListTasksParams/builder) (.pageSize (int 100)) (.historyLength (int 100)) .build) nil))))

(defn unanswered
  "The messages that an earlier process of the chat has not answered. The one that it worked
  on is first."
  [{:keys [store]}]
  (let [message (fn [^Task task again?]
                  (let [said (filter #(= Message$Role/ROLE_USER (.role ^Message %)) (.history task))]
                    (assoc (incoming (last said)) :id (.id task) :context (.contextId task) :caller (caller-of task) :reply? (some? (next said)) :again? again?)))
        {begun true others false} (group-by #(= TaskState/TASK_STATE_WORKING (.state (.status ^Task %))) (tasks store))]
    (concat (map #(message % true) begun)
            (for [^Task task others
                  :let [state (.state (.status task))]
                  ;; A reply takes the question out of the status.
                  :when (not (or (.isFinal state) (and (.isInterrupted state) (.message (.status task)))))]
              (message task false)))))

(defn- conversation [^Task task]
  (for [^Message message (cond-> (vec (.history task)) (.message (.status task)) (conj (.message (.status task))))]
    {:id (.messageId message) :from (if (= Message$Role/ROLE_USER (.role message)) :caller :agent) :text (text-of (.parts message)) :metadata (.metadata message)}))

(defn task
  "The :caller of a task and its :messages, or nil."
  [{:keys [^TaskStore store]} id]
  (when-let [task (.get store id)] {:caller (caller-of task) :messages (conversation task)}))

(defn asked
  "What other agents wanted, oldest first: :id, :caller, :open? and :text."
  [{:keys [store]}]
  (for [^Task task (tasks store)
        :let [said (filter #(= :caller (:from %)) (conversation task))]
        :when (not= "know" (get (:metadata (first said)) "parensail/kind"))]
    {:id (.id task) :caller (caller-of task) :open? (not (.isFinal (.state (.status task)))) :text (str/join "\n" (map :text said))}))

(defn- respond [^JSONRPCHandler handler request context]
  (condp instance? request
    SendMessageRequest (.onMessageSend handler request context)
    GetTaskRequest (.onGetTask handler request context)
    ListTasksRequest (.onListTasks handler request context)
    CancelTaskRequest (.onCancelTask handler request context)
    SendStreamingMessageRequest (do (.authorizeTaskAccess handler (.taskId (.message ^MessageSendParams (.getParams ^SendStreamingMessageRequest request))) context nil)
                                    (.onMessageSendStream handler request context))
    SubscribeToTaskRequest (.onSubscribeToTask handler request context)
    GetExtendedAgentCardRequest (.onGetExtendedCardRequest handler request context)
    CreateTaskPushNotificationConfigRequest (.setPushNotificationConfig handler request context)
    GetTaskPushNotificationConfigRequest (.getPushNotificationConfig handler request context)
    ListTaskPushNotificationConfigsRequest (.listPushNotificationConfigs handler request context)
    DeleteTaskPushNotificationConfigRequest (.deletePushNotificationConfig handler request context)))

(defn- written ^String [^A2AResponse response]
  (let [id (.getId response)
        result (.getResult response)]
    (cond
      (.getError response) (JSONRPCUtils/toJsonRPCErrorResponse id (.getError response))
      (instance? ListTasksResponse response) (JSONRPCUtils/toJsonRPCListTasksResultResponse id (ProtoUtils$ToProto/listTasksResult result))
      (instance? SendMessageResponse response) (JSONRPCUtils/toJsonRPCResultResponse id (ProtoUtils$ToProto/taskOrMessage result))
      :else (JSONRPCUtils/toJsonRPCResultResponse id (ProtoUtils$ToProto/task result)))))

(defn refuse!
  "The answer to a request that nobody reads."
  [problem]
  (JSONRPCUtils/toJsonRPCErrorResponse
   nil (case problem
         :too-long (InvalidRequestError. nil "The request is too long." nil)
         :not-json (ContentTypeNotSupportedError. nil "Send a request as application/json." nil))))

(defn call!
  "Answers one request. Returns the text of the answer, or a publisher of events."
  [{:keys [handler]} caller version ^String body]
  (let [id (volatile! nil)
        refuse (fn [id error] (JSONRPCUtils/toJsonRPCErrorResponse id error))]
    (try
      (let [^A2ARequest request (JSONRPCUtils/parseRequestBody body "")
            _ (vreset! id (.getId request))
            answer (respond handler request (ServerCallContext. (AuthenticatedUser. caller) {} #{} version))]
        (if (instance? Flow$Publisher answer) answer (written answer)))
      (catch A2AError e (refuse @id e))
      (catch InvalidParamsJsonMappingException e (refuse (.getId e) (InvalidParamsError. (ex-message e))))
      (catch MethodNotFoundJsonMappingException e (refuse (.getId e) (MethodNotFoundError. nil (ex-message e) nil)))
      (catch IdJsonMappingException e (refuse (.getId e) (InvalidRequestError. nil (ex-message e) nil)))
      (catch JsonMappingException e (refuse nil (InvalidRequestError. nil (ex-message e) nil)))
      (catch JsonSyntaxException e (refuse nil (JSONParseError. (ex-message e))))
      (catch JsonProcessingException e (refuse nil (JSONParseError. (ex-message e))))
      (catch IllegalStateException _ (refuse nil (InvalidRequestError. nil "Expected a JSON-RPC 2.0 request." nil)))
      (catch IllegalArgumentException e (refuse @id (InvalidParamsError. (ex-message e))))
      (catch Exception _ (refuse @id (org.a2aproject.sdk.spec.InternalError. "Internal error"))))))

(defn event-text [response n] (SseFormatter/formatResponseAsSSE response n))

;; Client

(defonce ^:private http
  (delay (JdkA2AHttpClient. (-> (HttpClient/newBuilder) (.version HttpClient$Version/HTTP_1_1) (.connectTimeout (Duration/ofSeconds 10)) .build))))

(defn- transport ^JSONRPCTransport [{:keys [url]}]
  (JSONRPCTransport. @http nil (AgentInterface. "JSONRPC" url) nil))

(defn- authorized [{:keys [token]}]
  (ClientCallContext. {} {"Authorization" (str "Bearer " token)}))

(defn- causes [e] (take-while some? (iterate ex-cause e)))

(defn- outcome
  "A failed call as data: the other agent refused it, or nobody has answered. An
  interrupt stays one, whatever the SDK has put around it."
  [e]
  (let [refused (some #(when (instance? A2AError %) %) (causes e))]
    (cond (some #(instance? InterruptedException %) (causes e)) (InterruptedException.)
          (instance? TaskNotFoundError refused) (ex-info "The other chat no longer has this message." {:problem :refused} e)
          refused (ex-info (ex-message refused) {:problem :refused} e)
          :else (ex-info (str "The other chat does not answer: " (ex-message (last (causes e)))) {:problem :unreachable} e))))

(defmacro ^:private calling [& body]
  `(try ~@body
        (catch A2AClientException e# (throw (outcome e#)))
        (catch A2AClientHTTPError e# (throw (outcome e#)))
        (catch IOException e# (throw (outcome e#)))))

(defn- seen-status [^TaskStatus status]
  {:state (str (.state status)) :ended? (.isFinal (.state status)) :said (some->> (.message status) .parts text-of) :said-id (some-> (.message status) .messageId)})

(defn- seen
  "What the sender needs of a task."
  [^Task task]
  (assoc (seen-status (.status task)) :id (.id task)
         :answer (when (seq (.artifacts task)) (text-of (mapcat Artifact/.parts (.artifacts task))))))

(defn- seen-after
  "The same after an event."
  [task event]
  (condp instance? event
    Task (seen event)
    TaskStatusUpdateEvent (merge task (seen-status (.status ^TaskStatusUpdateEvent event)))
    TaskArtifactUpdateEvent (assoc task :answer (text-of (.parts (.artifact ^TaskArtifactUpdateEvent event))))
    task))

(defn arrived
  "The task of a message that the other agent has already, or nil. A crash can come between
  its arrival and the answer to it. context belongs to one message and the replies to it."
  [peer context message-id]
  (calling
   (let [params (-> (ListTasksParams/builder) (.contextId context) (.historyLength (int 100)) .build)]
     (some (fn [^Task task] (when (some #(= message-id (.messageId ^Message %)) (.history task)) (seen task)))
           (.tasks (.listTasks (transport peer) params (authorized peer)))))))

(defn send!
  "Sends a message, or the reply to a question about a task. The other agent has
  saved it when this returns the task."
  [peer {:keys [message-id task-id context text chain kind]}]
  (calling
   (let [message (-> (Message/builder) (.role Message$Role/ROLE_USER) (.messageId message-id) (.taskId task-id) (.contextId context)
                     (.parts (List/of (TextPart. text))) (.metadata ^Map {"parensail/chain" chain "parensail/kind" (name (or kind :act))}) .build)
         configuration (-> (MessageSendConfiguration/builder) (.returnImmediately true) .build)]
     (seen (.sendMessage (transport peer) (MessageSendParams. message configuration nil) (authorized peer))))))

(defn fetch! [peer id]
  (calling (seen (.getTask (transport peer) (TaskQueryParams. id) (authorized peer)))))

(defn withdraw! [peer id]
  (calling (.cancelTask (transport peer) (CancelTaskParams. id) (authorized peer))))

(defn follow!
  "Calls changed! with the task now and after each change, then closed! at the end
  of the connection. Returns a function that closes it."
  [peer id changed! closed!]
  (calling
   (let [transport (transport peer)
         task (atom nil)]
     (.subscribeToTask transport (TaskIdParams. id)
                       (reify Consumer (accept [_ event] (changed! (swap! task seen-after event))))
                       (reify Consumer (accept [_ _] (closed!)))
                       (authorized peer))
     #(.close transport))))
