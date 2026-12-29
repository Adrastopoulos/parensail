(ns parensail.provider.access
  "The credential of a model service that signs the person in with their account, in
  place of a key. A profile has :sign-in, which names a known service or is a map
  with :authorization-endpoint, :token-endpoint, :client-id and :scope."
  (:require [parensail.config :as config]
            [parensail.protocol.oauth :as oauth]
            [parensail.protocol.oauth.discovery :as discovery]
            [parensail.provider :as provider]
            [parensail.provider.services :as services]))

(defn- description [{:keys [sign-in]}]
  (let [{:keys [authorization-endpoint token-endpoint client-id gives-key?] :as found}
        (if (map? sign-in) sign-in (some #(when (= sign-in (:id %)) (:sign-in %)) services/known))]
    (when-not (and (discovery/secure? authorization-endpoint) (discovery/secure? token-endpoint) (or client-id gives-key?))
      (throw (ex-info ":sign-in must name a known service, or have :authorization-endpoint, :token-endpoint and :client-id." {})))
    found))

(defn- target [id {:keys [base-url] :as profile}]
  (let [found (description profile)]
    {:name (name id) :url base-url
     ;; Another address must never get this sign-in.
     :id (str "model service " (name id) " at " base-url)
     :config (select-keys found [:client-id :client-secret-env :scope :port :redirect-uri])
     :found (merge {:scopes #{} :auth-methods ["client_secret_post"]}
                   (select-keys found [:authorization-endpoint :token-endpoint :gives-key? :resource :issuer]))}))

(defn lasting
  "A sign-in for the model stays, also when the chat is not saved."
  [context]
  (update context :settings dissoc :no-history))

(defn credential
  "The :sign-in for `provider/connect`. context has the :settings that choose the storage."
  [context id profile]
  (let [target (target id profile)
        ask (fn [f]
              (try (or (f) (throw (ex-info (str "You are not signed in to " (name id) ". Use (setup) or (login " (pr-str (name id)) ").") {})))
                   (catch clojure.lang.ExceptionInfo e
                     (throw (if (:temporary (ex-data e)) (ex-info (ex-message e) {:transient true} e) e)))))]
    {:token #(ask (fn [] (oauth/token context target)))
     :renew! (fn [refused] (ask #(oauth/renew! context target refused)))}))

(defn sign-in!
  "Opens the browser and waits for the person."
  [context id profile]
  (let [target (target id profile)]
    (oauth/sign-in! context target {:stale (oauth/current context target)})
    nil))

(defn keep!
  "Moves the sign-in of a service to lasting storage, under its name in the settings."
  [from to id new-id profile]
  (oauth/keep! from to (target id profile) (target new-id profile)))

(defn sign-out! [context id profile]
  (oauth/sign-out! context (target id profile)))

(defn signed-in? [context id profile]
  (some? (oauth/current context (target id profile))))

(defn connect
  "The connection to the service that the settings select."
  [{:keys [provider profile] :as settings} env]
  (provider/connect
   (cond-> (config/connection-options settings env)
     (:sign-in profile) (assoc :sign-in (credential (lasting {:settings settings}) (keyword provider) profile)))))
