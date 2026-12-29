(ns parensail.protocol.mcp.access
  "The credentials of MCP servers over HTTP: from environment variables, from
  commands, or from a sign-in in the browser."
  (:require [clojure.string :as str]
            [parensail.workspace.host :as host]
            [parensail.protocol.oauth :as oauth]
            [parensail.protocol.oauth.discovery :as discovery]
            [parensail.security.secrets :as secrets]))

(def ^:private keep-ms (* 5 60 1000))

(defn open
  "options has the :settings that choose where sign-ins are kept, :event! and
  optionally :open-browser!. Without settings they stay in memory."
  [options]
  (merge {:settings {:no-history true}} options {:values (atom {})}))

(defn- host-env [variable]
  (let [value (System/getenv variable)]
    (when (str/blank? value)
      (throw (ex-info (str "Set the environment variable " variable ".") {})))
    value))

(defn- run-command [header line]
  (let [failed! #(throw (ex-info (str "The command for the header " header " " %) {}))
        {:keys [exit stdout]} (try (host/execute (host/command (System/getProperty "user.home") ["/bin/sh" "-c" line])
                                                 {:read-stdout slurp} 30)
                                   (catch clojure.lang.ExceptionInfo _ (failed! "did not finish.")))
        value (some-> stdout str/trim)]
    ;; Its output can hold a part of a credential.
    (when-not (zero? exit) (failed! (str "failed with exit code " exit ". :headers takes a shell line that prints the value, such as cat FILE, not the value.")))
    (when-not (and value (re-matches #"[\x20-\x7e]+" value)) (failed! "printed no usable value."))
    value))

(defn- command-headers [{:keys [values]} server {:keys [headers]}]
  (into {} (for [[header line] headers
                 :let [{:keys [value at]} (get @values [server header])
                       now (System/currentTimeMillis)
                       value (if (and value (< (- now at) keep-ms))
                               value
                               (let [value (run-command header line)]
                                 (swap! values assoc [server header] {:value value :at now})
                                 value))]]
             (do (secrets/note! value (last (str/split value #" ")))
                 [header value]))))

(defn- target [server {:keys [url oauth]}]
  {:name (name server) :url url :config oauth})

(defn- signs-in?
  "Whether a sign-in can give the credential. The names with a namespace are our own servers."
  [server {:keys [url token-env api-key-env headers]}]
  (and url (not token-env) (not api-key-env) (nil? (namespace server))
       (not-any? #(.equalsIgnoreCase "Authorization" %) (keys headers))))

(defn headers
  "The credentials for a request now, by header name."
  [access server {:keys [url token-env api-key-env] :as config}]
  (when (and (or token-env api-key-env (:headers config)) (not (discovery/secure? url)))
    (throw (ex-info "Use an HTTPS or loopback address with credentials." {})))
  (let [token (when (and (signs-in? server config) (discovery/secure? url)) (oauth/token access (target server config)))]
    (cond-> (command-headers access server config)
      token-env (assoc "Authorization" (str "Bearer " (host-env token-env)))
      api-key-env (assoc "x-api-key" (host-env api-key-env))
      token (assoc "Authorization" (str "Bearer " token)))))

(defn- sign-in-needed [server]
  (ex-info (str "Sign in with (login \"" (name server) "\").") {:sign-in true}))

(defn- ask! [{:keys [approve]} server {:keys [url]}]
  (when-not (and approve
                 (try (approve {:login (name server) :url url})
                      ;; Nobody is there to answer.
                      (catch clojure.lang.ExceptionInfo _ false)))
    (throw (sign-in-needed server))))

(defn recover!
  "Gets other credentials after the server refused those in sent. Returns the way
  it used, or nil when nothing is left to try. tried has the earlier ways."
  [{:keys [values approve] :as access} server config {:keys [status challenge sent]} tried]
  (let [stale (some-> (get sent "Authorization") (str/replace-first "Bearer " ""))
        renewable? (and (= 401 status) (signs-in? server config) (discovery/secure? (:url config)))]
    (cond
      (and (seq (:headers config)) (not (tried :commands)))
      (do (swap! values #(reduce (fn [values header]
                                   (cond-> values
                                     (= (get sent header) (get-in values [[server header] :value])) (dissoc [server header])))
                                 % (keys (:headers config))))
          :commands)

      (and renewable? stale (not (tried :renewal)) (oauth/renew! access (target server config) stale))
      :renewal

      (and renewable? (not (tried :sign-in)))
      (do (when-not approve (throw (sign-in-needed server)))
          (oauth/sign-in! access (target server config)
                          {:challenge challenge :stale stale :approve! #(ask! access server config)})
          :sign-in))))

(defn state [access server {:keys [url] :as config}]
  (if (and (signs-in? server config) (discovery/secure? url))
    (try (oauth/state access (target server config))
         (catch clojure.lang.ExceptionInfo e
           (if (:temporary (ex-data e)) :unreachable (throw e))))
    :none))

(defn- signing-target [server {:keys [url] :as config}]
  (when-not (signs-in? server config)
    (throw (ex-info (if url "It uses the credentials of your configuration." "Only servers with a :url have a sign-in.") {})))
  (when-not (discovery/secure? url)
    (throw (ex-info "Use an HTTPS or loopback address with credentials." {})))
  (target server config))

(defn sign-in!
  "Signs in for a person who asked for it, also when there is a sign-in already."
  [access server {:keys [url] :as config}]
  (let [target (signing-target server config)
        stale (oauth/current access target)]
    (oauth/sign-in! access target {:challenge (:challenge (discovery/probe url)) :stale stale})
    nil))

(defn sign-out! [access server config]
  (oauth/sign-out! access (signing-target server config)))
