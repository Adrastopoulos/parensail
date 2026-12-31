(ns parensail.protocol.mcp
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform.program :as program]
            [parensail.protocol.mcp.access :as access]
            [parensail.protocol.oauth.discovery :as discovery]
            [parensail.security.secrets :as secrets])
  (:import [io.modelcontextprotocol.client McpAsyncClient McpClient]
           [io.modelcontextprotocol.client.transport HttpClientStreamableHttpTransport McpHttpClientTransportAuthorizationException
            ServerParameters]
           [io.modelcontextprotocol.client.transport.customizer McpSyncHttpClientRequestCustomizer]
           [io.modelcontextprotocol.json McpJsonDefaults McpJsonMapper TypeRef]
           [io.modelcontextprotocol.spec McpClientTransport McpError McpSchema McpTransportException
            McpSchema$CallToolRequest McpSchema$Implementation]
           [java.io BufferedWriter Closeable IOException]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpRequest$Builder]
           [java.time Duration]
           [java.util List]
           [java.util.concurrent CompletableFuture ExecutionException TimeUnit TimeoutException]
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

(defn- start-process
  "The program of a server. A plugin also names its :cwd and has the values of its :variables."
  ^Process [{:keys [command args env cwd variables]}]
  (let [params (-> (ServerParameters/builder command)
                   (.env (update-vals env host-env))
                   .build)
        builder (ProcessBuilder. ^List (into [command] args))]
    ;; The SDK's parameters add only basics such as PATH and HOME.
    (doto (.environment builder)
      .clear
      (.putAll (.getEnv params))
      (.putAll (or variables {})))
    (when cwd (.directory builder (io/file cwd)))
    (program/converse! builder)))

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

(defn- http-transport
  "headers is an atom with the credentials for the next requests. They win over those that a
  plugin has fixed."
  [{:keys [^String url fixed-headers]} headers]
  ;; The transport's HTTP client does not follow redirects, so the token stays here.
  (let [address (URI/create url)]
    (-> (HttpClientStreamableHttpTransport/builder url)
        (.endpoint url)
        (.httpRequestCustomizer
         (reify McpSyncHttpClientRequestCustomizer
           (customize [_ request _ uri _ _]
             (when (= address uri)
               (doseq [[header value] (concat fixed-headers @headers)] (.setHeader ^HttpRequest$Builder request header value))))))
        .build)))

(defn- connect [{:keys [command] :as config}]
  (let [^Sinks$One ended (Sinks/one)
        headers (atom nil)
        catalog (atom nil)
        transport (if command
                    (stdio-transport (start-process config) ended)
                    (http-transport config headers))]
    {:ended (.asMono ended)
     :headers headers :catalog catalog
     :client (-> (McpClient/async transport)
                 (.toolsChangeConsumer (reify Function
                                         (apply [_ _]
                                           (reset! catalog (Object.))
                                           (Mono/empty))))
                 (.clientInfo (.build (McpSchema$Implementation/builder "parensail" "dev")))
                 (.initializationTimeout (Duration/ofSeconds 30))
                 (.requestTimeout (Duration/ofSeconds 60))
                 .build)}))

(defn- disconnect [{:keys [^McpAsyncClient client]}]
  ;; An HTTP server that is gone cannot acknowledge the end of its session.
  (try (.block (.closeGracefully client) (Duration/ofSeconds 10))
       (catch Exception _ nil)))

;; connections holds nil after close.
(defrecord Session [servers connections access limited]
  Closeable
  (close [_]
    (run! disconnect (vals (locking connections
                             (first (reset-vals! connections nil)))))))

(defn enabled
  "The configured servers without those that have :enabled false."
  [servers]
  (into {} (remove #(false? (:enabled (val %)))) servers))

(defn open-session
  "Takes a map of server keyword to a stdio command or HTTP URL. :env maps a
  subprocess variable to one of ours. HTTP :token-env and :api-key-env name the
  environment variables for a bearer token and an x-api-key header respectively.
  :headers maps a header to a shell line that prints its value, and :oauth sets up
  the sign-in in the browser. For options see parensail.protocol.mcp.access/open."
  ([servers] (open-session servers nil))
  ([servers options] (->Session servers (atom {}) (access/open options) (atom {}))))

(defn attended
  "The same session for calls that may ask a person to sign in, with approve."
  [session approve]
  (assoc-in session [:access :approve] approve))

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
  "Remove credentials and configured environment values before an MCP response leaves
  the host, including after parsing a structured result embedded in a text block."
  [{:keys [token-env api-key-env env]} response]
  (secrets/redact response
                  (->> (cond-> (vals env) token-env (conj token-env) api-key-env (conj api-key-env))
                       (keep #(System/getenv %)) (remove str/blank?))))

(defn- refusal
  "The status and challenge of a server that does not accept the credentials."
  [e]
  (when-let [^McpHttpClientTransportAuthorizationException refused
             (some #(when (instance? McpHttpClientTransportAuthorizationException %) %) (take-while some? (iterate ex-cause e)))]
    (let [response (.getResponseInfo refused)]
      {:status (.statusCode response)
       :challenge (discovery/challenge (.allValues (.headers response) "WWW-Authenticate"))})))

(defn- failure [server config e]
  (let [cause (McpError/findRootCause e)
        refused (:status (refusal e))
        message (cond refused (str "The server refused access (HTTP " refused ").")
                      (instance? TimeoutException cause) "The server did not answer in time."
                      (ex-message cause) (ex-message cause)
                      :else (.getSimpleName (class cause)))
        ;; The SDK's streamable HTTP transport puts the status only in this
        ;; prefix. Never derive it from arbitrary JSON or server instructions.
        status (when (:url config)
                 (or refused
                     (when (instance? McpTransportException cause)
                       (some-> (re-find #"^Received unexpected status code: (\d{3})(?:,|$)" message) second parse-long))))
        message (if (= 429 status) "HTTP 429 (rate limited)." (redact config message))]
    ;; The cause can hold the request headers, so do not attach it.
    (ex-info (str "MCP server " server ": " (subs message 0 (min 4000 (count message))))
             (cond-> {:server server} status (assoc :http-status status)))))

(defn- send-once [{:keys [connections]} server config headers send]
  (let [{:keys [^McpAsyncClient client ended] :as connection} (connection connections server config)
        initialized? (.isInitialized client)]
    (reset! (:headers connection) headers)
    (try
      (->edn (.block (^[Iterable] Mono/firstWithSignal [(send client) ended])))
      (catch Exception e
        (reset! (:catalog connection) (Object.))
        ;; A failed initial handshake needs a fresh transport. For an
        ;; expired session the SDK already owns re-initialization; closing
        ;; it here races that handshake. Never replay the failed request.
        (when (or (::ended (ex-data e)) (and (not initialized?) (not (.isInitialized client))))
          (discard connections server connection))
        (throw e)))))

(defn- send-with-credentials
  "A server that refuses the credentials has not run the request, so it can go again."
  [{:keys [access] :as session} server config send]
  (loop [tried #{}]
    (let [headers (access/headers access server config)
          [answer refused e] (try [(send-once session server config headers send)]
                                  (catch Exception e
                                    (if-let [refused (refusal e)] [nil refused e] (throw e))))]
      (if-not refused
        answer
        (if-let [way (access/recover! access server config (assoc refused :sent headers) tried)]
          (recur (conj tried way))
          (throw e))))))

(defn- config-of [{:keys [servers]} server]
  (or (get servers server)
      (throw (ex-info (str "Unknown MCP server: " server) {}))))

;; A 429 from this transport has no response headers. Refuse new work for a minute
;; on this endpoint, including other tools and names for it. Never wait or replay.
(defn- now [] (System/nanoTime))

(defn- paused [server]
  (ex-info (str "Not sent: calls to MCP server " server " are paused. Don't wait or retry. Use another source or report the gap.")
           {:server server :rate-limited true :not-sent true}))

(defn available!
  "Throws before asking for permission if this server has already refused requests."
  [{:keys [limited] :as session} server]
  (when-let [url (:url (config-of session server))]
    (when-let [until (get @limited url)]
      (when (pos? (- until (now))) (throw (paused server))))))

(defn- limit! [{:keys [limited access]} server url]
  (let [at (now)
        [before after] (swap-vals! limited #(if (some-> (get % url) (- at) pos?) % (assoc % url (+ at 60000000000))))]
    (when (and (not (identical? before after)) (:event! access))
      ((:event! access) {:type :notice :text (str "The server " (name server) " reached its rate limit (HTTP 429). Calls to it are paused for a minute. Nothing will retry automatically.")})))
  (ex-info (str "MCP server " server " reached its rate limit (HTTP 429). Don't wait or retry. Use another source or report the gap.")
           {:server server :rate-limited true :http-status 429}))

(defn- request [session server send]
  (available! session server)
  (let [config (config-of session server)]
    (binding [secrets/*known* (atom #{})]
      (try
        (secrets/redact (if (:url config)
                          (send-with-credentials session server config send)
                          (send-once session server config nil send)))
        (catch InterruptedException e (throw e))
        (catch Exception e
          (let [error (failure server config e)]
            (throw (if (= 429 (:http-status (ex-data error))) (limit! session server (:url config)) error))))))))

(defn tools [session server]
  (mapv (fn [{:keys [name description inputSchema]}]
          (cond-> {:name name :input-schema inputSchema}
            description (assoc :description description)))
        (:tools (request session server #(.listTools ^McpAsyncClient %)))))

(defn- catalog-of [{:keys [connections]} server]
  (some-> connections deref (get server) :catalog))

(defn- discover! [session server]
  (let [active (catalog-of session server)
        ticket (Object.)
        _ (when active (reset! active ticket))
        result (redact (get-in session [:servers server]) (tools session server))]
    ;; A new connection starts at nil. A list change during the
    ;; request replaces the marker, so a late reply cannot undo it.
    (when-let [catalog (catalog-of session server)]
      (compare-and-set! catalog (when (identical? catalog active) ticket) {:tools result}))
    result))

(defn catalog
  "One discovery yields every schema. Reuse that redacted result only on the
  connection it came from."
  [session server refresh?]
  (or (when-not refresh? (:tools (some-> (catalog-of session server) deref)))
      (discover! session server)))

(defn known-tool
  "A tool of the server, or nil if the server does not list it."
  [session server tool]
  (available! session server)
  (some #(when (= tool (:name %)) %) (catalog session server false)))

(defn call [session server tool arguments]
  (let [{:keys [content structuredContent isError]}
        (request session server
                 #(.callTool ^McpAsyncClient %
                             (-> (McpSchema$CallToolRequest/builder tool)
                                 (.arguments (McpJsonDefaults/getMapper) (json/write-str arguments))
                                 .build)))]
    (cond-> {:content content :error? (boolean isError)}
      (some? structuredContent) (assoc :structured-content structuredContent))))

;; Sign-ins

(defn logins
  "The state of each configured HTTP server: :signed-in, :needed, :optional, :none or :unreachable."
  [{:keys [servers access]}]
  (->> servers
       (filter (fn [[server {:keys [url]}]] (and url (nil? (namespace server)))))
       (sort-by key)
       (mapv (fn [[server config]] [server (future (access/state access server config))]))
       (mapv (fn [[server state]]
               {:server (name server)
                :state (try @state (catch ExecutionException e (throw (failure server (get servers server) (ex-cause e)))))}))))

(defn listing
  "The servers of the settings: those over HTTP as `logins` returns them, and each local
  program with the state :program."
  [{:keys [servers] :as session}]
  (into (vec (for [[server {:keys [url]}] (sort-by key servers) :when (and (not url) (nil? (namespace server)))]
               {:server (name server) :state :program}))
        (logins session)))

(defn- change-login! [{:keys [access connections] :as session} server change!]
  (let [config (config-of session server)]
    (binding [secrets/*known* (atom #{})]
      (try (change! access server config)
           (catch InterruptedException e (throw e))
           (catch Exception e (throw (failure server config e)))))
    ;; The server keeps its session for the earlier account.
    (when-let [connection (get @connections server)] (discard connections server connection))
    nil))

(defn sign-in! [session server] (change-login! session server access/sign-in!))
(defn sign-out! [session server] (change-login! session server access/sign-out!))
