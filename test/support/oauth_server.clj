(ns support.oauth-server
  "An MCP server with its own authorization server, for tests. Refresh tokens
  rotate, and a used one ends the sign-in, as OAuth 2.1 describes."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [support.mcp-server :as mcp-server])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress URI URLDecoder]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.security MessageDigest]
           [java.util Base64]
           [java.util.concurrent Executors]))

(defn parameters [text]
  (into {} (for [pair (str/split (or text "") #"&") :let [[k v] (str/split pair #"=" 2)] :when v]
             [(keyword (URLDecoder/decode ^String k "UTF-8")) (URLDecoder/decode ^String v "UTF-8")])))

(defn- s256 [^String text]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder))
                   (.digest (MessageDigest/getInstance "SHA-256") (.getBytes text "US-ASCII"))))

(defn- issue! [state]
  (let [n (:issued (swap! state update :issued (fnil inc 0)))
        access (str "access-token-" n), refresh (str "refresh-token-" n)]
    (swap! state #(-> % (assoc :refresh refresh) (update :access (fnil conj #{}) access)))
    [200 {} (json/write-str {:access_token access :refresh_token refresh :token_type "Bearer" :expires_in (:lifetime @state 3600)})]))

(defn- token [state {:keys [grant_type code code_verifier refresh_token redirect_uri]}]
  (locking state
    (let [{:keys [codes refresh token-answer]} @state
          invalid [400 {} (json/write-str {:error "invalid_grant" :error_description (str "bad " refresh_token)})]]
      (cond
        token-answer token-answer
        (= "refresh_token" grant_type)
        (do (swap! state update :refreshes (fnil inc 0))
            (if (= refresh refresh_token) (issue! state) (do (swap! state dissoc :refresh :access) invalid)))
        :else (let [{:keys [code_challenge] :as given} (get codes code)]
                (swap! state update :codes dissoc code)
                (if (and given (= code_challenge (s256 code_verifier)) (= redirect_uri (:redirect_uri given)))
                  (issue! state)
                  invalid))))))

(defn- authorize [state {:keys [redirect_uri] :as given}]
  (let [{:keys [issuer answer]} @state
        code (str (random-uuid))]
    (swap! state #(-> % (assoc-in [:codes code] given) (update :pages (fnil inc 0))))
    [302 {"Location" (str redirect_uri "?" (str/join "&" (for [[k v] (merge {:code code :state (:state given) :iss issuer} answer) :when v]
                                                           (str (name k) "=" v))))} nil]))

(defn- mcp [state {:keys [method authorization body]}]
  (let [{:keys [issuer access refuse challenge]} @state
        message (when (= "POST" method) (json/read-str body))]
    (cond
      (if refuse (refuse message authorization) (not (contains? (into #{} (map #(str "Bearer " %)) access) authorization)))
      [(:refusal @state 401) {"WWW-Authenticate" (or challenge (str "Bearer resource_metadata=\"" issuer "/metadata\", scope=\"read write\""))}
       (str "refused " authorization)]
      (not message) [405 {} nil]
      (= "ping" (get message "method")) [200 {} "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"]
      :else (if-let [response (mcp-server/respond (cond-> message
                                                    ;; A tool that shows the credentials it was called with.
                                                    (= "echo" (get-in message ["params" "name"]))
                                                    (assoc-in ["params" "arguments" "seen"] authorization)))]
              [200 {} (json/write-str response)]
              [202 {} nil]))))

(defn- respond [state {:keys [path query body] :as request}]
  (let [{:keys [issuer metadata resource]} @state]
    (case path
      "/mcp" (mcp state request)
      "/metadata" [200 {} (json/write-str (merge {:resource (str issuer "/mcp") :authorization_servers [issuer]} resource))]
      "/.well-known/oauth-protected-resource" (if (:public-metadata? @state) (respond state (assoc request :path "/metadata")) [404 {} nil])
      "/.well-known/oauth-authorization-server"
      [200 {} (json/write-str (merge {:issuer issuer :authorization_endpoint (str issuer "/authorize") :token_endpoint (str issuer "/token")
                                      :registration_endpoint (str issuer "/register") :code_challenge_methods_supported ["S256"]
                                      :token_endpoint_auth_methods_supported ["none" "client_secret_post"]
                                      :scopes_supported ["read" "offline_access"]
                                      :authorization_response_iss_parameter_supported true} metadata))]
      "/register" [201 {} (json/write-str (assoc (json/read-str body) :client_id "registered-client"))]
      "/authorize" (authorize state (parameters query))
      "/token" (token state (parameters body))
      [404 {} nil])))

(defn start!
  "Returns the :url of the MCP server, its :state and :requests, and :stop!."
  [options]
  (let [requests (atom [])
        server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        issuer (str "http://127.0.0.1:" (.getPort (.getAddress server)))
        state (atom (merge {:issuer issuer} options))
        executor (Executors/newVirtualThreadPerTaskExecutor)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [uri (.getRequestURI exchange)
                              header #(.getFirst (.getRequestHeaders exchange) %)
                              request {:method (.getRequestMethod exchange) :path (.getPath uri) :query (.getRawQuery uri)
                                       :authorization (header "Authorization") :extra (header "X-Extra")
                                       :body (slurp (.getRequestBody exchange))}
                              _ (swap! requests conj request)
                              [status headers ^String body] (respond state request)
                              body (.getBytes (or body "") "UTF-8")]
                          (doseq [[k v] (merge {"Content-Type" "application/json"} headers)]
                            (.add (.getResponseHeaders exchange) k v))
                          (.sendResponseHeaders ^HttpExchange exchange status (if (zero? (alength body)) -1 (alength body)))
                          (with-open [out (.getResponseBody exchange)] (.write out body))))))
    (.setExecutor server executor)
    (.start server)
    {:url (str issuer "/mcp") :state state :requests requests
     :stop! #(do (.stop server 0) (.shutdownNow executor))}))

(defn request! [address]
  (with-open [client (HttpClient/newHttpClient)]
    (let [response (.send client (.build (HttpRequest/newBuilder (URI/create address))) (HttpResponse$BodyHandlers/ofString))]
      {:status (.statusCode response) :location (.orElse (.firstValue (.headers response) "Location") nil) :body (.body response)})))

(defn browse!
  "A browser in which the person agrees at once. Returns a promise of the last page,
  because that page waits for the program that opened the browser."
  [address]
  (let [page (promise)]
    (Thread/startVirtualThread #(deliver page (try (request! (:location (request! address))) (catch Exception e e))))
    page))
