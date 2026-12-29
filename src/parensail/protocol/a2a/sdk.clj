(ns parensail.protocol.a2a.sdk
  "The Agent2Agent protocol 1.0 by its official Java SDK: requests, answers and
  events on the wire, and the client. Loaded with the first message, so that a
  chat without messages does not pay for it.

  The SDK's own request handler keeps answers in a queue in memory until a thread
  saves them, and a refused cancellation ends the task there. So the tasks here
  are those of parensail.protocol.a2a.tasks."
  (:require [clojure.string :as str]
            [parensail.protocol.a2a.tasks :as tasks])
  (:import [com.google.gson JsonSyntaxException]
           [java.io IOException]
           [java.net.http HttpClient HttpClient$Version]
           [java.time Duration OffsetDateTime]
           [java.util List Map]
           [java.util.concurrent Executor Flow$Publisher]
           [java.util.function Consumer]
           [mutiny.zero BackpressureStrategy Tube TubeConfiguration ZeroPublisher]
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
           [org.a2aproject.sdk.server.auth AuthenticatedUser]
           [org.a2aproject.sdk.server.requesthandlers RequestHandler]
           [org.a2aproject.sdk.server.tasks InMemoryTaskStore]
           [org.a2aproject.sdk.server.util.sse SseFormatter]
           [org.a2aproject.sdk.spec A2AClientException A2AClientHTTPError A2AError AgentCapabilities AgentCard AgentInterface AgentSkill Artifact
            CancelTaskParams ContentTypeNotSupportedError HTTPAuthSecurityScheme InvalidParamsError InvalidRequestError JSONParseError
            ListTasksParams Message Message$Role MessageSendConfiguration MessageSendParams MethodNotFoundError
            PushNotificationNotSupportedError SecurityRequirement Task TaskArtifactUpdateEvent TaskIdParams TaskNotCancelableError
            TaskNotFoundError TaskQueryParams TaskState TaskStatus TaskStatusUpdateEvent TextPart UnsupportedOperationError]
           [org.a2aproject.sdk.transport.jsonrpc.handler JSONRPCHandler]))

;; The SDK looks for its HTTP server on the class path. Ours is in parensail.protocol.a2a.
(System/setProperty "org.a2aproject.sdk.transport.jsonrpc.skipValidation" "true")

;; Tasks on the wire

(defn- text-message ^Message [id role text {task :id :keys [context]}]
  (-> (Message/builder) (.messageId id) (.role role) (.parts (List/of (TextPart. text)))
      (.taskId task) (.contextId context) .build))

(defn- status ^TaskStatus [{:keys [id state at answer messages] :as task}]
  (let [said (cond (= "TASK_STATE_COMPLETED" state) nil
                   answer (text-message (str id "-status") Message$Role/ROLE_AGENT answer task)
                   (= "TASK_STATE_INPUT_REQUIRED" state) (let [{:keys [id text]} (peek messages)]
                                                           (text-message id Message$Role/ROLE_AGENT text task)))]
    (TaskStatus. (TaskState/valueOf state) said (OffsetDateTime/parse at))))

(defn- artifact ^Artifact [{:keys [id state answer]}]
  (when (and answer (= "TASK_STATE_COMPLETED" state))
    (-> (Artifact/builder) (.artifactId (str id "-answer")) (.name "Answer") (.parts (List/of (TextPart. answer))) .build)))

(defn- wire
  "A task as the protocol shows it, with the last n messages."
  (^Task [task] (wire task nil))
  (^Task [{:keys [id context messages] :as task} n]
   (let [history (mapv (fn [{:keys [id from text]}]
                         (text-message id (if (= :caller from) Message$Role/ROLE_USER Message$Role/ROLE_AGENT) text task))
                       (if n (take-last n messages) messages))]
     (-> (Task/builder) (.id id) (.contextId context) (.status (status task)) (.history ^List history)
         (.artifacts (some-> (artifact task) list)) .build))))

(defn- text-of [parts]
  (when-not (every? #(instance? TextPart %) parts)
    (throw (ContentTypeNotSupportedError. nil "This agent reads only text parts." nil)))
  (let [text (str/join "\n\n" (map TextPart/.text parts))]
    (when (str/blank? text) (throw (InvalidParamsError. "The message is empty.")))
    text))

;; Server

(defn- error-of
  "A refusal of the tasks as an error of the protocol."
  [e]
  (let [message (ex-message e)]
    (case (:problem (ex-data e))
      :missing (TaskNotFoundError.)
      :not-cancelable (TaskNotCancelableError. ^String message)
      :unsupported (UnsupportedOperationError. nil message nil)
      :invalid (InvalidParamsError. ^String message)
      :refused (org.a2aproject.sdk.spec.InternalError. ^String message)
      e)))

(defmacro ^:private answering [& body]
  `(try ~@body (catch clojure.lang.ExceptionInfo e# (throw (error-of e#)))))

(defn- called [^ServerCallContext context]
  (assoc (.get (.getState context) "chat") :caller (.getUsername (.getUser context))))

(defn- accept! [^MessageSendParams params context]
  (let [{:keys [inbox caller accepted!]} (called context)
        message (.message params)
        text (text-of (.parts message))
        some-text #(when-not (str/blank? %) %)]
    (when-not (= Message$Role/ROLE_USER (.role message)) (throw (InvalidParamsError. "A message to an agent has the role ROLE_USER.")))
    (when (some-> (.configuration params) .taskPushNotificationConfig) (throw (PushNotificationNotSupportedError.)))
    (let [{:keys [task new?]} (tasks/accept! inbox caller {:message-id (.messageId message) :task-id (some-text (.taskId message))
                                                           :context (some-text (.contextId message)) :text text
                                                           :chain (some-> (.metadata message) (get "parensail/chain") long)
                                                           :kind (some-> (.metadata message) (get "parensail/kind"))})]
      (when new? (accepted! task))
      task)))

(defn- waits? [{:keys [state]}] (or (tasks/ended state) (= "TASK_STATE_INPUT_REQUIRED" state)))

(defn- await-answer [inbox id]
  (let [answered (promise)
        unwatch (tasks/watch! inbox id (fn [_ task] (when (waits? task) (deliver answered task))))]
    (try @answered (finally (unwatch)))))

(defn- history-length [^MessageSendParams params]
  (some-> (.configuration params) .historyLength))

(defn- changes
  "The events that turn one task into the next."
  [before {:keys [id context state] :as task} n]
  (if (nil? before)
    [(wire task n)]
    (cond->> [(TaskStatusUpdateEvent. id (status task) context nil)]
      (and (tasks/ended state) (artifact task)) (cons (TaskArtifactUpdateEvent. id (artifact task) context false true nil)))))

(defn- events
  "The task now, and each change of it until its end."
  ^Flow$Publisher [inbox id n]
  (ZeroPublisher/create
   (.withBackpressureStrategy (TubeConfiguration.) BackpressureStrategy/UNBOUNDED_BUFFER)
   (reify Consumer
     (accept [_ tube]
       (let [^Tube tube tube
             unwatch (tasks/watch! inbox id (fn [before task]
                                              (run! #(.send tube %) (changes before task n))
                                              (when (tasks/ended (:state task)) (.complete tube))))]
         (.whenTerminates tube unwatch))))))

;; Every answer is a task, never a bare message of the protocol: a turn takes long,
;; and only a task can be found again after a lost connection or a restart. Messages
;; and answers are text, as the card says.
(def ^:private request-handler
  (reify RequestHandler
    (onGetTask [_ params context]
      (answering (let [{:keys [inbox caller]} (called context)]
                   (wire (tasks/find! inbox caller (.id ^TaskQueryParams params)) (.historyLength ^TaskQueryParams params)))))
    (onListTasks [_ params context]
      ;; This store of the SDK filters, sorts and pages.
      (let [{:keys [inbox caller]} (called context)
            store (InMemoryTaskStore.)]
        (doseq [task (tasks/owned inbox caller)] (.save store (wire task) false))
        (.list store ^ListTasksParams params context)))
    (onCancelTask [_ params context]
      (answering (let [{:keys [inbox caller]} (called context)]
                   (wire (tasks/withdraw! inbox caller (.id ^CancelTaskParams params))))))
    (onMessageSend [_ params context]
      (answering (let [{:keys [inbox]} (called context)
                       {:keys [id] :as task} (accept! params context)
                       now? (some-> (.configuration ^MessageSendParams params) .returnImmediately true?)]
                   (wire (if now? task (await-answer inbox id)) (history-length params)))))
    (onMessageSendStream [_ params context]
      (answering (events (:inbox (called context)) (:id (accept! params context)) (history-length params))))
    (onSubscribeToTask [_ params context]
      (events (:inbox (called context)) (.id ^TaskIdParams params) nil))
    (authorizeTaskAccess [_ id context _operation]
      (when-not (or (nil? id) (.isEmpty ^String id))
        (answering (let [{:keys [inbox caller]} (called context)]
                     (when (tasks/ended (:state (tasks/find! inbox caller id)))
                       (throw (UnsupportedOperationError. nil "This task has ended." nil)))))))
    (onCreateTaskPushNotificationConfig [_ _ _] (throw (PushNotificationNotSupportedError.)))
    (onGetTaskPushNotificationConfig [_ _ _] (throw (PushNotificationNotSupportedError.)))
    (onListTaskPushNotificationConfigs [_ _ _] (throw (PushNotificationNotSupportedError.)))
    (onDeleteTaskPushNotificationConfig [_ _ _] (throw (PushNotificationNotSupportedError.)))))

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

(defn server [url ^Executor executor]
  (let [card (card url)]
    {:card (JsonUtil/toJson card) :handler (JSONRPCHandler. card request-handler executor)}))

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
  "Answers one request. chat has the :inbox, and :accepted! for a new message.
  Returns the text of the answer, or a publisher of events."
  [{:keys [handler]} chat caller version ^String body]
  (let [id (volatile! nil)
        refuse (fn [id error] (JSONRPCUtils/toJsonRPCErrorResponse id error))]
    (try
      (let [^A2ARequest request (JSONRPCUtils/parseRequestBody body "")
            _ (vreset! id (.getId request))
            answer (respond handler request (ServerCallContext. (AuthenticatedUser. caller) {"chat" chat} #{} version))]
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
  {:state (str (.state status)) :said (some->> (.message status) .parts text-of) :said-id (some-> (.message status) .messageId)})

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
