(ns parensail.provider.services
  "Model services as data, and what they tell about their models."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.provider :as provider])
  (:import [java.time OffsetDateTime]
           [java.util.concurrent ExecutionException TimeUnit TimeoutException]))

(def known (edn/read-string (slurp (io/resource "parensail/provider/services.edn"))))

(defn- within
  "Runs f, but not longer than ms."
  [ms f]
  (let [job (future (f))]
    (try (.get ^java.util.concurrent.Future job ms TimeUnit/MILLISECONDS)
         (catch TimeoutException _ (throw (ex-info "No answer in time." {:transient true})))
         (catch ExecutionException e (throw (ex-cause e)))
         (finally (future-cancel job)))))

(defn connection
  "A connection that asks only once. credential is :api-key or :sign-in of `provider/connect`."
  [service credential]
  (provider/connect (merge (select-keys service [:protocol :base-url]) {:retry-waits []} credential)))

;; What a model is good for

(def ^:private other-work
  "Words for models that do not chat with tools, or only for some
  accounts. Most lists do not tell this in another way."
  #"(?i)(^|[^a-z])(embed\w*|rerank\w*|moderation|whisper|tts|speech|transcribe|audio|live|realtime|image|video|dall|sora|ocr|guard|search|research|instruct|cyber)([^a-z]|$)")

(defn- date [{:keys [created created_at]}]
  (or (when (number? created) (long created))
      (when (string? created_at) (try (.toEpochSecond (OffsetDateTime/parse created_at)) (catch java.time.DateTimeException _ nil)))
      0))

(defn- tools?
  "Whether an entry says that the model can call tools. Nil if it does not tell."
  [{:keys [supported_parameters capabilities type]}]
  (cond
    (sequential? supported_parameters) (boolean (some #{"tools"} supported_parameters))
    (sequential? capabilities) (boolean (some #{"tools"} capabilities))
    (and (string? type) (re-find #"embedding" type)) false
    (map? capabilities) (let [told (keep capabilities [:function_calling :trained_for_tool_use])] (when (seq told) (every? true? told)))))

(defn- ends? [{:keys [shutdown_date deprecated_at deprecation expiration_date]}]
  (boolean (or shutdown_date deprecated_at deprecation expiration_date)))

(defn- default
  "The best first choice: a loaded model of a local server, the first one of a ranked
  list, or else the newest. Variants of one release add words to its name, so among
  those of the same day the shortest name is the plain one."
  [ranked? entries]
  (let [good (remove #(or (false? (tools? %)) (ends? %)) entries)
        good (or (seq (remove #(re-find other-work (:id %)) good)) good)
        good (or (seq (filter #(seq (:loaded_instances %)) good)) good)]
    (when (seq good)
      (if ranked?
        (first good)
        (let [newest (apply max (map date good))]
          (first (sort-by (comp count :id) (filter #(< (- newest 86400) (date %)) good))))))))

(defn- more
  "What a local server tells beside its model list, by model ID. It is only for a
  better first choice, so nothing happens without it."
  [{{:keys [path each] :as from} :more :as service} ids]
  (when from
    (try
      (let [connection (connection (assoc service :base-url (:base-url from)) nil)]
        (within 3000
                #(if each
                   (into {} (pmap (fn [id] [id (try (provider/fetch connection path {each id}) (catch clojure.lang.ExceptionInfo _ nil))]) (take 40 ids)))
                   (into {} (map (juxt :key identity)) (:models (provider/fetch connection path nil))))))
      (catch clojure.lang.ExceptionInfo _ nil))))

(defn models
  "The models of a service, as maps with :id, a :detail to show, and one :default?.
  That one is first. Throws an error of the provider if the credential is refused."
  [{:keys [list check ranked?] :as service} credential]
  (let [connection (connection service credential)
        entries (within 20000 (fn []
                                (when check (provider/fetch connection check nil))
                                (provider/listing connection (or list "/models"))))
        details (more service (map :id entries))
        entries (->> entries
                     (map #(merge (select-keys (get details (:id %)) [:capabilities :type :loaded_instances]) %))
                     (reduce (fn [found entry] (if (contains? (:ids found) (:id entry)) found
                                                   (-> found (update :ids conj (:id entry)) (update :entries conj entry))))
                             {:ids #{} :entries []})
                     :entries)
        entries (if ranked? entries (sort-by date > entries))
        {best :id} (default ranked? entries)]
    (->> entries
         (map (fn [{:keys [id] :as entry}]
                {:id id :default? (= id best)
                 :detail (str/join " · " (remove nil? [(when (= id best) "default")
                                                       (when-let [tokens (provider/window entry)]
                                                         (str (if (< tokens 1000000) (str (quot tokens 1000) "k") (str (quot tokens 1000000) "M")) " tokens"))
                                                       (when (seq (:loaded_instances entry)) "loaded")
                                                       (when (false? (tools? entry)) "cannot call tools")]))}))
         (sort-by (fn [{:keys [id default?]}] (cond default? 0 (re-find other-work id) 2 :else 1)))
         vec)))

;; Another address

(defn- addresses
  "The address as typed, and with the version that people forget."
  [text]
  (let [text (str/replace (str/trim text) #"/+$" "")
        text (cond (re-find #"^[a-zA-Z][a-zA-Z0-9+.-]*://" text) text
                   (re-find #"^(localhost|127\.0\.0\.1|\[::1\])([:/]|$)" text) (str "http://" text)
                   :else (str "https://" text))]
    (cond-> [text] (not (re-find #"/v\d\w*$" text)) (conj (str text "/v1")))))

(defn probe
  "Finds out how an address speaks. Returns the :base-url and :protocol that list
  models, or :refused? if it wants another credential, or :no-list?. Throws if
  nothing answers."
  [text credential]
  (let [answer (fn [service]
                 (try (within 15000 #(provider/listing (connection service credential) "/models"))
                      (assoc service :lists? true)
                      (catch clojure.lang.ExceptionInfo e
                        (let [{:keys [status]} (ex-data e)]
                          (cond (#{401 403} status) (assoc service :refused? true :error e)
                                (or (and status (< status 500)) (= provider/no-list (ex-message e))) (assoc service :no-list? true)
                                :else (throw e))))))
        answers (reduce (fn [answers service]
                          (let [answer (answer service)]
                            (if (:lists? answer) (reduced [answer]) (conj answers answer))))
                        [] (for [base-url (addresses text), protocol [:openai-chat :anthropic-messages]]
                             {:base-url base-url :protocol protocol}))]
    (or (first (remove :no-list? answers))
        ;; Nothing lists models, so the address with a version is more likely.
        (assoc (peek answers) :protocol :openai-chat))))

;; This computer

(defn found
  "The known services that are ready here: with a key in the environment or as a
  running server, in the order of the list."
  [env]
  (->> known
       (mapv (fn [{:keys [key-env local?] :as service}]
               (future (cond
                         (and key-env (not (str/blank? (env key-env)))) (assoc service :found :key)
                         local? (try (let [models (within 1500 #(provider/listing (connection service nil) "/models"))]
                                       (assoc service :found :server :count (count models)))
                                     (catch Exception _ nil))))))
       (keep deref)
       vec))
