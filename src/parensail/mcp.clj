(ns parensail.mcp
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [io.modelcontextprotocol.client McpAsyncClient McpClient]
           [io.modelcontextprotocol.client.transport HttpClientStreamableHttpTransport ServerParameters]
           [io.modelcontextprotocol.json McpJsonDefaults McpJsonMapper TypeRef]
           [io.modelcontextprotocol.spec McpClientTransport McpError McpSchema
            McpSchema$CallToolRequest McpSchema$Implementation]
           [java.io BufferedWriter Closeable IOException]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpRequest]
           [java.time Duration]
           [java.util List]
           [java.util.concurrent CompletableFuture TimeUnit TimeoutException]
           [java.util.function Function]
           [reactor.core.publisher Mono Sinks Sinks$EmitFailureHandler Sinks$One]
           [reactor.core.scheduler Schedulers]))

;; The SDK logs through SLF4J, which otherwise prints a warning that it has no provider.
(System/setProperty "slf4j.internal.verbosity" "ERROR")

(defn- host-env [variable]
  (let [value (System/getenv variable)]
    (when (str/blank? value)
      (throw (ex-info (str "Set the environment variable " variable ".") {})))
    value))

(defn- edn-key [k]
  ;; Other names, such as "a b", cannot be read back as keywords.
  (if (re-matches #"[A-Za-z_$][\w$.-]*" k) (keyword k) k))

(defn- ->edn [value]
  (json/read-str (.writeValueAsString (McpJsonDefaults/getMapper) value) :key-fn edn-key))

(defn- start-process ^Process [{:keys [command args env]}]
  (let [params (-> (ServerParameters/builder command)
                   (.env (update-vals env host-env))
                   .build)
        builder (ProcessBuilder. ^List (into [command] args))]
    ;; The SDK's parameters add only basics such as PATH and HOME.
    (doto (.environment builder)
      .clear
      (.putAll (.getEnv params)))
    (.start builder)))

(defn- stop-process [^Process process]
  (let [handles (with-open [descendants (.descendants process)]
                  (into [(.toHandle process)] (.toList descendants)))
        exits (map #(.onExit ^ProcessHandle %) handles)]
    (run! #(.destroy ^ProcessHandle %) handles)
    (-> (CompletableFuture/allOf (into-array CompletableFuture exits))
        (.completeOnTimeout nil 3 TimeUnit/SECONDS)
        .join)
    (run! #(.destroyForcibly ^ProcessHandle %) handles)
    (.destroyForcibly process)))

(defn- parse-message [^McpJsonMapper mapper line]
  ;; Some servers also print logs to stdout.
  (try (McpSchema/deserializeJsonRpcMessage mapper line)
       (catch IOException _ nil)
       (catch IllegalArgumentException _ nil)))

(defn- exit-error [^Process process stderr]
  (let [exited (.waitFor process 1 TimeUnit/SECONDS)]
    (ex-info (str "The server closed the connection"
                  (when exited (str " with exit status " (.exitValue process)))
                  ".\n" (deref stderr 1000 nil))
             {::ended true})))

(defn- stdio-transport
  ;; The SDK's stdio transport gives the server our whole environment, reports a
  ;; server that cannot start only as a timeout, and leaves one that ignores SIGTERM.
  [^Process process ^Sinks$One ended]
  (let [mapper (McpJsonDefaults/getMapper)
        ^BufferedWriter input (io/writer (.getOutputStream process) :encoding "UTF-8")
        stderr (future (with-open [lines (io/reader (.getErrorStream process) :encoding "UTF-8")]
                         (str/join "\n" (take-last 20 (line-seq lines)))))]
    (reify McpClientTransport
      (connect [_ handler]
        (future
          (try
            (with-open [output (io/reader (.getInputStream process) :encoding "UTF-8")]
              (doseq [message (keep #(parse-message mapper %) (line-seq output))]
                (.subscribe ^Mono (.apply ^Function handler (Mono/just message)))))
            (finally
              (.emitError ended (exit-error process stderr) Sinks$EmitFailureHandler/FAIL_FAST))))
        (Mono/empty))
      (sendMessage [_ message]
        (-> (Mono/fromRunnable
             (fn []
               (let [line (str (.writeValueAsString mapper message) "\n")]
                 ;; A server that stopped reading reports why when its stdout ends.
                 (try (locking input (.write input line) (.flush input))
                      (catch IOException _ nil)))))
            (.subscribeOn (Schedulers/boundedElastic))))
      (closeGracefully [_] (Mono/fromRunnable #(stop-process process)))
      (unmarshalFrom [_ data type] (.convertValue mapper data ^TypeRef type)))))

(defn- http-transport [{:keys [^String url token-env api-key-env]}]
  ;; The transport's HTTP client does not follow redirects, so the token stays here.
  (let [uri (URI/create url)
        request (HttpRequest/newBuilder)]
    (when (or token-env api-key-env)
      (when-not (or (= "https" (.getScheme uri))
                    (and (= "http" (.getScheme uri))
                         (#{"localhost" "127.0.0.1" "[::1]"} (.getHost uri))))
        (throw (ex-info "Use an HTTPS or loopback address with credentials." {})))
      (when token-env (.header request "Authorization" (str "Bearer " (host-env token-env))))
      (when api-key-env (.header request "x-api-key" (host-env api-key-env))))
    (-> (HttpClientStreamableHttpTransport/builder url)
        (.endpoint url)
        (.requestBuilder request)
        .build)))

(defn- connect [{:keys [command] :as config}]
  (let [^Sinks$One ended (Sinks/one)
        transport (if command
                    (stdio-transport (start-process config) ended)
                    (http-transport config))]
    {:ended (.asMono ended)
     :client (-> (McpClient/async transport)
                 (.clientInfo (.build (McpSchema$Implementation/builder "parensail" "dev")))
                 (.initializationTimeout (Duration/ofSeconds 30))
                 (.requestTimeout (Duration/ofSeconds 60))
                 .build)}))

(defn- disconnect [{:keys [^McpAsyncClient client]}]
  ;; An HTTP server that is gone cannot acknowledge the end of its session.
  (try (.block (.closeGracefully client) (Duration/ofSeconds 10))
       (catch Exception _ nil)))

;; connections holds nil after close.
(defrecord Session [servers connections]
  Closeable
  (close [_]
    (run! disconnect (vals (locking connections
                             (first (reset-vals! connections nil)))))))

(defn open-session
  "Takes a map of server keyword to a stdio command or HTTP URL. :env maps a
  subprocess variable to one of ours. HTTP :token-env and :api-key-env name the
  environment variables for a bearer token and an x-api-key header respectively."
  [servers]
  (->Session servers (atom {})))

(defn- connection [connections server config]
  (locking connections
    (when-not @connections (throw (ex-info "The session is closed." {})))
    (or (get @connections server)
        (get (swap! connections assoc server (connect config)) server))))

(defn- discard [connections server connection]
  (locking connections
    (when (identical? connection (get @connections server))
      (swap! connections dissoc server)))
  (disconnect connection))

(defn redact
  "Remove configured environment values before an MCP response leaves the host,
  including after parsing a structured result embedded in a text block."
  [{:keys [token-env api-key-env env]} response]
  (let [values (->> (cond-> (vals env) token-env (conj token-env) api-key-env (conj api-key-env))
                    (keep #(System/getenv %)) (remove str/blank?) (sort-by count >))]
    (if (seq values)
      (walk/postwalk (fn [x]
                       (if (string? x)
                         (reduce #(str/replace %1 %2 "[redacted]") x values)
                         x)) response)
      response)))

(defn- failure [server config e]
  (let [cause (McpError/findRootCause e)
        message (cond (instance? TimeoutException cause) "The server did not answer in time."
                      (ex-message cause) (ex-message cause)
                      :else (.getSimpleName (class cause)))
        ;; The SDK's streamable HTTP transport puts the status only in this
        ;; prefix. Never derive it from arbitrary JSON or server instructions.
        status (when (:url config)
                 (some-> (re-find #"^Received unexpected status code: (\d{3})(?:,|$)" message) second parse-long))
        message (if (= 429 status) "HTTP 429 (rate limited)." (redact config message))]
    ;; The cause can hold the request headers, so do not attach it.
    (ex-info (str "MCP server " server ": " (subs message 0 (min 4000 (count message))))
             (cond-> {:server server} status (assoc :http-status status)))))

(defn- request [{:keys [servers connections]} server send]
  (let [config (or (get servers server)
                   (throw (ex-info (str "Unknown MCP server: " server) {})))]
    (try
      (let [{:keys [^McpAsyncClient client ended] :as connection} (connection connections server config)
            initialized? (.isInitialized client)]
        (try
          (->edn (.block (^[Iterable] Mono/firstWithSignal [(send client) ended])))
          (catch Exception e
            ;; A failed initial handshake needs a fresh transport. For an
            ;; expired session the SDK already owns re-initialization; closing
            ;; it here races that handshake. Never replay the failed request.
            (when (or (::ended (ex-data e)) (and (not initialized?) (not (.isInitialized client))))
              (discard connections server connection))
            (throw e))))
      (catch Exception e
        (throw (failure server config e))))))

(defn tools [session server]
  (mapv (fn [{:keys [name description inputSchema]}]
          (cond-> {:name name :input-schema inputSchema}
            description (assoc :description description)))
        (:tools (request session server #(.listTools ^McpAsyncClient %)))))

(defn call [session server tool arguments]
  (let [{:keys [content structuredContent isError]}
        (request session server
                 #(.callTool ^McpAsyncClient %
                             (-> (McpSchema$CallToolRequest/builder tool)
                                 (.arguments (McpJsonDefaults/getMapper) (json/write-str arguments))
                                 .build)))]
    (cond-> {:content content :error? (boolean isError)}
      (some? structuredContent) (assoc :structured-content structuredContent))))
