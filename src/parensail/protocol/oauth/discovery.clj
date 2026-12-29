(ns parensail.protocol.oauth.discovery
  "Finds out how a server wants people to sign in: its protected resource
  metadata (RFC 9728), and the metadata of its authorization server (RFC 8414).
  Both are untrusted data."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.io IOException InputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers]
           [java.time Duration]))

;; It follows no redirects, so a request goes only to the address that was checked.
(def ^:private http
  (delay (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofSeconds 10)) .build)))

(defn- parse ^URI [url]
  (when (string? url)
    (let [^URI uri (try (URI/create url) (catch IllegalArgumentException _ nil))]
      (when (and uri (.getHost uri) (not (.getUserInfo uri))) uri))))

(defn loopback? [url]
  (boolean (some-> (parse url) .getHost str/lower-case #{"localhost" "127.0.0.1" "[::1]"})))

(defn secure?
  "Whether credentials can go to this address."
  [url]
  (let [scheme (some-> (parse url) .getScheme str/lower-case)]
    (or (= "https" scheme) (and (= "http" scheme) (loopback? url)))))

(defn host [url]
  (some-> (parse url) .getHost str/lower-case))

(defn- check!
  "Returns url. A server on the network must not send us to this computer."
  [server url]
  (when-not (and (secure? url) (or (loopback? server) (not (loopback? url))))
    (throw (ex-info "The sign-in uses an address that is not HTTPS." {})))
  url)

(defn send!
  "Sends a request. body is nil for GET. Returns :status and :json, the body when
  it is a JSON object. Never report the rest of a body: it can repeat a secret."
  [server url headers body]
  (let [request (-> (HttpRequest/newBuilder (parse (check! server url)))
                    (.timeout (Duration/ofSeconds 20))
                    (.header "Accept" "application/json"))]
    (doseq [[k v] headers] (.setHeader request k v))
    (when body (.POST request (HttpRequest$BodyPublishers/ofString body)))
    (try
      (let [^HttpResponse response (.send ^HttpClient @http (.build request)
                                          (HttpResponse$BodyHandlers/limiting (HttpResponse$BodyHandlers/ofString) 1048576))
            value (try (json/read-str (.body response) :key-fn keyword) (catch Exception _ nil))]
        {:status (.statusCode response) :json (when (map? value) value)})
      (catch IOException _
        (throw (ex-info (str "No answer from " (host url) ".") {:temporary true}))))))

(defn challenge
  "What the WWW-Authenticate values of an answer say about the sign-in."
  [values]
  (let [text (str/join ", " values)
        parameter (fn [name]
                    (when-let [[_ quoted plain] (re-find (re-pattern (str "(?i)(?:^|[\\s,])" name "\\s*=\\s*(?:\"((?:[^\"\\\\]|\\\\.)*)\"|([^\\s,\"]+))")) text)]
                      (not-empty (or (some-> quoted (str/replace #"\\(.)" "$1")) plain))))]
    {:resource-metadata (parameter "resource_metadata") :scope (parameter "scope")}))

(defn probe
  "Asks the server for a sign of life without credentials. It starts no MCP session."
  [url]
  (let [request (-> (HttpRequest/newBuilder (parse (check! url url)))
                    (.timeout (Duration/ofSeconds 10))
                    (.header "Content-Type" "application/json")
                    (.header "Accept" "application/json, text/event-stream")
                    (.POST (HttpRequest$BodyPublishers/ofString "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}"))
                    .build)]
    (try
      (let [^HttpResponse response (.send ^HttpClient @http request (HttpResponse$BodyHandlers/ofInputStream))]
        ;; An event stream can stay open.
        (.close ^InputStream (.body response))
        {:status (.statusCode response)
         :challenge (challenge (.allValues (.headers response) "WWW-Authenticate"))})
      (catch IOException _
        (throw (ex-info (str "No answer from " (host url) ".") {:temporary true}))))))

(defn- origin [^URI uri]
  (let [scheme (str/lower-case (.getScheme uri))
        port (.getPort uri)]
    (str scheme "://" (str/lower-case (.getHost uri)) ":" (if (neg? port) (if (= "https" scheme) 443 80) port))))

(defn- path [^URI uri]
  (str/replace (or (.getRawPath uri) "") #"/$" ""))

(defn- covers?
  "Whether a resource identifier is for this server: the same address or one above it."
  [resource server]
  (let [resource (parse resource)
        server (parse server)]
    (and resource (.getScheme resource) (= (origin resource) (origin server))
         (str/starts-with? (str (path server) "/") (str (path resource) "/")))))

(defn- fetch [server url]
  (let [{:keys [status json]} (send! server url nil nil)]
    (when (= 200 status) json)))

(defn protected-resource
  "The first valid metadata of the server, or nil when it has none."
  [server {:keys [resource-metadata]}]
  (let [uri (parse server)
        base (str (origin uri) "/.well-known/oauth-protected-resource")]
    (some (fn [url]
            (let [{:keys [resource authorization_servers] :as found} (fetch server url)]
              (when (and (covers? resource server) (sequential? authorization_servers)
                         (seq authorization_servers) (every? string? authorization_servers))
                found)))
          (distinct (cond->> [(str base (path uri)) base]
                      ;; An address that we may not use must not hide the usual places.
                      (and (secure? resource-metadata) (or (loopback? server) (not (loopback? resource-metadata))))
                      (cons resource-metadata))))))

(defn- same-issuer? [a b]
  ;; Google's resources name their issuer with a final slash, and the issuer does not.
  (and (string? a) (string? b) (= (str/replace a #"/$" "") (str/replace b #"/$" ""))))

(defn- authorization-server [server issuer]
  (let [uri (parse (check! server issuer))
        base (origin uri)
        path (path uri)]
    (or (some #(when-let [found (fetch server %)] (when (same-issuer? issuer (:issuer found)) found))
              (distinct [(str base "/.well-known/oauth-authorization-server" path)
                         (str base "/.well-known/openid-configuration" path)
                         (str base path "/.well-known/openid-configuration")]))
        (throw (ex-info (str "No valid metadata from the authorization server " (host issuer) ".") {})))))

(defn- strings [value]
  (when (sequential? value) (filterv string? value)))

(defn discover
  "How to sign in to a server, or nil when it does not say. challenge comes from its 401 answer."
  [server challenge]
  (when-let [{:keys [resource authorization_servers scopes_supported]} (protected-resource server challenge)]
    (let [{:keys [issuer authorization_endpoint token_endpoint registration_endpoint] :as found}
          (authorization-server server (first authorization_servers))]
      (when-not (some #{"S256"} (strings (:code_challenge_methods_supported found)))
        (throw (ex-info (str "The authorization server " (host issuer) " does not support PKCE with S256.") {})))
      {:resource resource :resource-scopes (strings scopes_supported)
       :issuer issuer
       :authorization-endpoint (check! server authorization_endpoint)
       :token-endpoint (check! server token_endpoint)
       :registration-endpoint (some->> registration_endpoint (check! server))
       :scopes (set (strings (:scopes_supported found)))
       ;; The default of RFC 8414.
       :auth-methods (or (strings (:token_endpoint_auth_methods_supported found)) ["client_secret_basic"])
       :sends-issuer? (true? (:authorization_response_iss_parameter_supported found))})))
