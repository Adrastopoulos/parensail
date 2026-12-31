(ns parensail.protocol.oauth
  "Signs a person in through their browser and keeps the access token fresh: to an
  MCP server, as the MCP authorization specification describes, or to a service that
  is known to work in this way.

  A context has the :settings that choose the storage, :event! for notices and
  optionally :open-browser!. A target has the server's :name, its :url and its
  :config, which is the :oauth map of the configuration. A service also has an :id
  for its stored sign-in, and :found, which is what an MCP server tells itself. With
  :gives-key? there, the service exchanges the code for an API key of the person."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [parensail.platform :as platform]
            [parensail.workspace.host :as host]
            [parensail.protocol.oauth.callback :as callback]
            [parensail.protocol.oauth.discovery :as discovery]
            [parensail.protocol.oauth.store :as store]
            [parensail.security.secrets :as secrets])
  (:import [java.net URLEncoder]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest SecureRandom]
           [java.util Base64]
           [java.util.concurrent ConcurrentHashMap ExecutionException]
           [java.util.concurrent.locks ReentrantLock]
           [java.util.function Function]))

(def ^:private answer-ms (* 5 60 1000))

(defn- encode [^String text] (URLEncoder/encode text StandardCharsets/UTF_8))

(defn- form [params]
  (str/join "&" (for [[k v] params :when v] (str (encode (name k)) "=" (encode v)))))

(defn- base64url [^bytes data]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) data))

(defn- random-text []
  (let [data (byte-array 32)]
    (.nextBytes (SecureRandom.) data)
    (base64url data)))

(defn- s256 [^String text]
  (base64url (.digest (MessageDigest/getInstance "SHA-256") (.getBytes text StandardCharsets/US_ASCII))))

(defn- code-of
  "An error code from another server, when it looks like one."
  [value]
  (when (and (string? value) (re-matches #"[\w.-]{1,64}" value)) value))

;; Clients

(defn- configured-secret [{:keys [client-secret client-secret-env]}]
  (let [secret (or client-secret
                   (when client-secret-env
                     (or (not-empty (System/getenv client-secret-env))
                         (throw (ex-info (str "Set the environment variable " client-secret-env ".") {})))))]
    (secrets/note! secret)
    secret))

(defn- secret-method [supported]
  (or (some (set supported) ["client_secret_basic" "client_secret_post"])
      (throw (ex-info "The authorization server supports no usable client authentication." {}))))

(defn- register! [server {:keys [registration-endpoint auth-methods]} redirect-uri scope]
  (when-not registration-endpoint
    (throw (ex-info "This server needs a registered client. Set :oauth {:client-id \"…\"} for it in the configuration." {})))
  (let [method (if (some #{"none"} auth-methods) "none" (secret-method auth-methods))
        {:keys [status json]}
        (discovery/send! server registration-endpoint {"Content-Type" "application/json"}
                         (json/write-str (cond-> {:client_name "Parensail" :application_type "native"
                                                  :redirect_uris [redirect-uri]
                                                  :grant_types ["authorization_code" "refresh_token"]
                                                  :response_types ["code"]
                                                  :token_endpoint_auth_method method}
                                           scope (assoc :scope scope))))
        {:keys [client_id client_secret token_endpoint_auth_method]} json]
    (secrets/note! client_secret)
    (when-not (and (<= 200 status 299) (string? client_id))
      (throw (ex-info (str "The authorization server did not register Parensail: "
                           (or (code-of (:error json)) (str "HTTP " status)) ".") {})))
    {:client-id client_id :client-secret client_secret
     :auth-method (cond (not client_secret) "none"
                        (#{"client_secret_basic" "client_secret_post"} token_endpoint_auth_method) token_endpoint_auth_method
                        :else (secret-method auth-methods))}))

(defn- client! [server {:keys [client-id] :as config} found redirect-uri scope]
  (if client-id
    ;; The secret stays where the person keeps it.
    {:client-id client-id
     :auth-method (if (configured-secret config) (secret-method (:auth-methods found)) "none")}
    (register! server found redirect-uri scope)))

;; Tokens

(defn- request-token!
  "Returns the new parts of a sign-in. An error has the :code of the server, or
  is :temporary."
  [server config {:keys [token-endpoint client-id client-secret auth-method resource]} params]
  (let [secret (when-not (= "none" auth-method) (or client-secret (configured-secret config)))
        basic? (and secret (= "client_secret_basic" auth-method))
        {:keys [status json]}
        (discovery/send! server token-endpoint
                         (cond-> {"Content-Type" "application/x-www-form-urlencoded"}
                           basic? (assoc "Authorization"
                                         (str "Basic " (.encodeToString (Base64/getEncoder)
                                                                        (.getBytes (str (encode client-id) ":" (encode secret)) StandardCharsets/UTF_8)))))
                         (form (cond-> (assoc params :resource resource)
                                 (not basic?) (assoc :client_id client-id)
                                 (and secret (not basic?)) (assoc :client_secret secret))))
        {:keys [access_token refresh_token expires_in ok error]} json
        lifetime (if (string? expires_in) (parse-long expires_in) expires_in)]
    ;; Slack reports an error with status 200.
    (when-not (and (<= 200 status 299) (not (false? ok)) (nil? error)
                   (string? access_token) (re-matches #"[\x21-\x7e]+" access_token))
      (let [code (code-of error)]
        (throw (ex-info (str "The authorization server gave no token: " (or code (str "HTTP " status)) ".")
                        (if (and code (< status 500) (not= 429 status)) {:code code} {:temporary true})))))
    (secrets/note! access_token refresh_token)
    (cond-> {:access-token access_token
             :expires-at (when (number? lifetime) (+ (System/currentTimeMillis) (long (* 1000 lifetime))))}
      (string? refresh_token) (assoc :refresh-token refresh_token))))

(defn- request-key!
  "Exchanges the code for an API key. It stays valid until the person removes it."
  [server {:keys [token-endpoint]} code verifier]
  (let [{:keys [status json]} (discovery/send! server token-endpoint {"Content-Type" "application/json"}
                                               (json/write-str {:code code :code_verifier verifier :code_challenge_method "S256"}))
        {:keys [key]} json]
    (when-not (and (<= 200 status 299) (string? key) (re-matches #"[\x21-\x7e]+" key))
      (throw (ex-info (str "The service gave no key: HTTP " status ".") {})))
    (secrets/note! key)
    {:access-token key}))

(defn- ends-within? [{:keys [expires-at]} ms]
  (boolean (and expires-at (< expires-at (+ (System/currentTimeMillis) ms)))))

(defn- uninterrupted
  "Runs f to its end, even when the caller stops waiting. A server forgets the old
  refresh token as soon as it sends a new one, so the new one must reach the disk."
  [f]
  (try @(future (f))
       (catch ExecutionException e (throw (ex-cause e)))))

(def ^:private refused
  "Codes of a refresh token that will never work again. The later ones are Slack's."
  #{"invalid_grant" "invalid_refresh_token" "token_revoked" "token_expired" "account_inactive"})

(defn- place
  "Where the sign-in is stored."
  [{:keys [id url]}]
  (or id url))

(defn- refresh! [settings {:keys [url config] :as target} {:keys [client-id refresh-token] :as saved}]
  (let [other-client? (and (:client-id config) (not= (:client-id config) client-id))
        forget! #(do (store/save! settings (place target) (dissoc saved :access-token :refresh-token :expires-at)) nil)]
    (if (or other-client? (nil? refresh-token))
      (forget!)
      (try
        ;; Only the token endpoint of the original sign-in gets the refresh token.
        (store/save! settings (place target) (merge saved (request-token! url config saved {:grant_type "refresh_token" :refresh_token refresh-token})))
        (catch clojure.lang.ExceptionInfo e
          (let [{:keys [code]} (ex-data e)]
            (if (or (refused code)
                    ;; The server has dropped a client that it registered itself.
                    (and (not (:client-id config)) (#{"invalid_client" "unauthorized_client"} code)))
              (forget!)
              (throw (ex-info (str "Cannot refresh the sign-in. " (ex-message e)) (ex-data e))))))))))

(defn renew!
  "Replaces an access token that is refused or ends. Returns the token to use
  now, or nil when the person must sign in again."
  [{:keys [settings]} target stale]
  (uninterrupted
   (fn []
     (store/exclusively
      settings (place target)
      (fn []
        (let [{:keys [access-token] :as saved} (store/load settings (place target))]
          (cond
            (nil? access-token) nil
            ;; Another process or call was faster.
            (and (not= stale access-token) (not (ends-within? saved 60000))) access-token
            :else (:access-token (refresh! settings target saved)))))))))

(defn token
  "The access token for a request now, or nil without a sign-in."
  [{:keys [settings] :as context} target]
  (let [{:keys [access-token refresh-token] :as saved} (store/load settings (place target))]
    (cond
      (nil? access-token) nil
      (not (ends-within? saved 60000)) access-token
      (and (nil? refresh-token) (not (ends-within? saved 0))) access-token
      :else (try (renew! context target access-token)
                 (catch clojure.lang.ExceptionInfo e
                   (if (and (:temporary (ex-data e)) (not (ends-within? saved 0)))
                     access-token
                     (throw e)))))))

;; Sign-in

(defn- open-browser! [url]
  ;; The person can also open the address from the notice.
  (try (host/execute (host/command (System/getProperty "user.home") (platform/open-url url)) {} 10)
       (catch clojure.lang.ExceptionInfo _ nil)))

(defn- requested-scope [{:keys [scope]} challenge {:keys [resource-scopes scopes]}]
  (let [wanted (or (not-empty scope) (:scope challenge) (not-empty (str/join " " resource-scopes)))
        words (some-> wanted str/trim (str/split #"\s+"))]
    (not-empty (str/join " " (distinct (cond-> (vec words) (scopes "offline_access") (conj "offline_access")))))))

(defn- authorization-url [{:keys [authorization-endpoint issuer resource gives-key?]} {:keys [client-id]} redirect-uri scope state verifier]
  (str authorization-endpoint (if (str/includes? authorization-endpoint "?") "&" "?")
       (form (if gives-key?
               {:callback_url redirect-uri :state state :key_label "Parensail" :code_challenge (s256 verifier) :code_challenge_method "S256"}
               (cond-> {:response_type "code" :client_id client-id :redirect_uri redirect-uri :state state
                        :code_challenge (s256 verifier) :code_challenge_method "S256" :resource resource :scope scope}
                 ;; Google gives a refresh token only then.
                 (= "accounts.google.com" (discovery/host issuer)) (assoc :access_type "offline" :prompt "consent"))))))

(defn- code! [{:keys [issuer sends-issuer?]} {:keys [wrong-state? iss error code] :as answer}]
  (cond
    (nil? answer) (throw (ex-info "The sign-in had no answer within 5 minutes." {}))
    wrong-state? (throw (ex-info "The sign-in was stopped, because an answer had the wrong state." {}))
    ;; Another server could have given this answer (RFC 9207).
    (if (and iss issuer) (not= iss issuer) sends-issuer?)
    (throw (ex-info "The sign-in was stopped, because the answer is not from the expected authorization server." {}))
    (= "access_denied" error) (throw (ex-info "The sign-in was denied in the browser." {}))
    error (throw (ex-info (str "The authorization server refused the sign-in: " (or (code-of error) "unknown error") ".") {}))
    (str/blank? code) (throw (ex-info "The answer of the authorization server has no code." {}))
    :else code))

(defn- authorize! [{:keys [settings event!] :as context} {:keys [name url config] :as target} challenge {:keys [gives-key?] :as found}]
  (let [state (random-text)
        verifier (random-text)
        scope (requested-scope config challenge found)
        {:keys [redirect-uri await! succeed! close!]} (callback/listen! config name state)]
    (try
      (let [client (when-not gives-key? (client! url config found redirect-uri scope))
            address (authorization-url found client redirect-uri scope state verifier)
            sign-in (merge (select-keys found [:issuer :token-endpoint :resource]) client)]
        (when event!
          (event! {:type :notice :address address :text (str "Sign in to " name " in your browser. If no page opens, open this address:\n" address)}))
        ((:open-browser! context open-browser!) address)
        (let [code (code! found (await! answer-ms))]
          (secrets/note! code verifier)
          (uninterrupted
           (fn []
             (let [tokens (if gives-key?
                            (request-key! url sign-in code verifier)
                            (request-token! url config sign-in {:grant_type "authorization_code" :code code
                                                                :redirect_uri redirect-uri :code_verifier verifier}))
                   saved (store/exclusively settings (place target) #(store/save! settings (place target) (merge sign-in tokens)))]
               (succeed!)
               (:access-token saved))))))
      (finally (close!)))))

(defn- check-issuer!
  "A server that suddenly names another authorization server must not get the
  client secret that the person configured for the first one."
  [saved {:keys [name config]} {:keys [issuer]}]
  (when (and (:issuer saved) (not= issuer (:issuer saved)) (or (:client-secret config) (:client-secret-env config)))
    (throw (ex-info (str name " now uses the authorization server " (discovery/host issuer) " instead of " (discovery/host (:issuer saved))
                         ". If you expect this, use (logout \"" name "\") and sign in again.") {}))))

(defonce ^:private ^ConcurrentHashMap signing-in (ConcurrentHashMap.))

(defn sign-in!
  "Signs in and returns the access token. approve! runs first, and throws to stop.
  Only one sign-in for a server runs at a time: a call that waited for another one
  uses its token, unless that is the stale one."
  [{:keys [settings] :as context} {:keys [name url] :as target} {:keys [challenge stale approve!]}]
  (let [^ReentrantLock lock (.computeIfAbsent signing-in (place target) (reify Function (apply [_ _] (ReentrantLock.))))]
    (.lockInterruptibly lock)
    (try
      (let [{:keys [access-token] :as saved} (store/load settings (place target))]
        (if (and access-token (not= stale access-token))
          access-token
          (let [found (or (:found target)
                          (discovery/discover url challenge)
                          (throw (ex-info (str name " does not say how to sign in. Configure its credentials with :token-env, :api-key-env or :headers.") {})))]
            (check-issuer! saved target found)
            (when approve! (approve!))
            (authorize! context target challenge found))))
      (finally (.unlock lock)))))

(defn current
  "The stored access token, as it is."
  [{:keys [settings]} target]
  (:access-token (store/load settings (place target))))

(defn sign-out! [{:keys [settings]} target]
  (store/exclusively settings (place target) #(store/forget! settings (place target))))

(defn keep!
  "Moves a sign-in from the storage of one context to that of another, where it
  belongs to new-target."
  [from to target new-target]
  (when-let [saved (store/load (:settings from) (place target))]
    (store/exclusively (:settings to) (place new-target) #(store/save! (:settings to) (place new-target) saved))
    (sign-out! from target)))

(defn state
  "Whether the person is :signed-in, a sign-in is :needed or :optional, or the server has :none."
  [{:keys [settings]} {:keys [url]}]
  (let [{:keys [access-token refresh-token] :as saved} (store/load settings url)]
    (if (and access-token (or refresh-token (not (ends-within? saved 0))))
      :signed-in
      (let [{:keys [status challenge]} (discovery/probe url)]
        (cond (= 401 status) :needed
              ;; Google's servers refuse only the calls of tools. Others work without a sign-in.
              (discovery/protected-resource url challenge) :optional
              :else :none)))))
