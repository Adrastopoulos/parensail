(ns parensail.setup-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.config :as config]
            [parensail.provider :as provider]
            [parensail.provider.access :as access]
            [parensail.provider.services :as services]
            [parensail.setup :as setup]
            [parensail.setup.search :as search]
            [parensail.workspace.web :as web]
            [support.http :as http]
            [support.oauth-server :as oauth-server]
            [support.person :as person])
  (:import [com.sun.net.httpserver HttpExchange]
           [java.io File]
           [java.net URLDecoder]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.security MessageDigest]
           [java.util Base64]))

(def ^:private models
  "{\"data\":[{\"id\":\"old-1\",\"created\":1},{\"id\":\"new-2-mini\",\"created\":200000},{\"id\":\"new-2\",\"created\":200001},{\"id\":\"new-embedding\",\"created\":200002}]}")

(defn- with-service
  "Calls f with the address of a service, a directory for the settings and the requests.
  respond gets a request and returns a status and a body."
  [respond f]
  (let [dir (.toFile (Files/createTempDirectory "setup" (make-array FileAttribute 0)))]
    (try
      (http/with-provider :openai-chat (repeat (fn [^HttpExchange exchange]
                                                 (let [[status body headers] (respond http/*request*)]
                                                   ((http/respond status (or headers {}) body) exchange))))
        (fn [{:keys [base-url]} requests] (f {:base-url base-url :dir dir :requests requests})))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))

(defn- wants-key [header value]
  (fn [{:keys [headers target]}]
    (cond (not (str/ends-with? target "/v1/models")) [404 "{}"]
          (= value (headers header)) [200 models]
          :else [401 "{}"])))

(defn- converse! [{:keys [^File dir env shown] :as options} & answers]
  (setup/converse! (merge {:env (or env {}) :file (io/file dir "config.edn") :settings {:workspace (str (io/file "src")) :state-dir (io/file dir "state")}}
                          (dissoc options :dir :env :shown))
                   (person/asker (or shown (atom [])) answers)))

(defn- connection [{:keys [dir env]}]
  (let [settings (config/settings (config/read-config (str (io/file dir "config.edn"))) {} {})]
    [(:model settings) (access/connect (assoc settings :workspace (str (io/file "src")) :state-dir (io/file dir "state")) (or env {}))]))

(defn- files [^File dir] (into {} (for [^File file (.listFiles dir) :when (.isFile file)] [(.getName file) (slurp file)])))

(defmacro ^:private with-known [services & body]
  `(with-redefs [services/known ~services] ~@body))

(deftest a-key-in-the-environment-needs-no-question
  (with-service (wants-key "authorization" "Bearer sk-env")
    (fn [{:keys [base-url dir]}]
      (with-known [{:id :first :name "First" :protocol :openai-chat :base-url "http://127.0.0.1:9/v1" :key-env "FIRST"}
                   {:id :one :name "One" :protocol :openai-chat :base-url base-url :key-env "ONE"}]
        (let [shown (atom []) env {"ONE" "sk-env"}
              {:keys [use]} (setup/converse! {:env env :file (io/file dir "config.edn")}
                                             ;; Only Enter.
                                             {:form! (fn [{:keys [items] :as form}] (swap! shown conj form) {:value (:value (first items))})
                                              :during! (fn [_ run!] [(run! identity)])})
              [model connection] (connection {:dir dir :env env})]
          (is (= ["One" "First" "Another address"] (map :label (:items (first @shown)))))
          (is (= [2 {:provider :one :model "new-2"} "new-2"] [(count @shown) use model]))
          (is (= 4 (count (provider/models connection))))
          (is (= ["config.edn"] (keys (files dir))))
          (is (not (str/includes? (str (files dir)) "sk-env")))
          (testing "the search server is an entry like any other"
            (let [{:keys [web mcp]} (config/read-config (str (io/file dir "config.edn")))]
              (is (contains? mcp (get-in web [:search :server])))
              (is (= mcp (web/servers web mcp)))
              (is (not (web/unnamed? web mcp))))))))))

(deftest who-has-no-name-for-the-search-server-reads-once-what-to-add
  (let [root (.toFile (Files/createTempDirectory "search" (make-array FileAttribute 0)))
        settings (fn [name more] (merge {:save? true :state-dir (io/file root name)} more))]
    (try
      (let [own (settings "own" {:web {:api-key-env "MY_KEY"} :mcp {}})
            text (search/advise! own)
            [web mcp] (map #(edn/read-string (second (re-find (re-pattern (str "(?m)^  " % " (.*)$")) text))) [:web :mcp])]
        (is (nil? (search/advise! own)))
        (is (= mcp (web/servers web mcp)) "Both lines work as they are.")
        (is (= "MY_KEY" (:api-key-env (val (first mcp))))))
      (is (some? (search/advise! (settings "other" {:web true}))))
      (doseq [more [{:web {:search false}} {} {:web true :save? false}
                    {:web {:search {:server :mine :tool "find"}} :mcp {:mine {:url "http://localhost:1"}}}]]
        (is (nil? (search/advise! (settings "quiet" more))) (str more)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-wrong-key-leads-back-to-the-question-and-saves-nothing
  (with-service (wants-key "authorization" "Bearer sk-right")
    (fn [{:keys [base-url dir]}]
      (with-known [{:id :one :name "One" :protocol :openai-chat :base-url base-url :key-env "ONE"}]
        (let [shown (atom [])]
          (is (thrown-with-msg? Exception #"Nothing was saved" (converse! {:dir dir :shown shown} "One" "sk-wrong" :stop)))
          (is (= "One refused the key (HTTP 401)." (:problem (last @shown))))
          (is (empty? (files dir)))
          (converse! {:dir dir} "One" "sk-wrong" "sk-right" "new-2")
          (is (= 4 (count (provider/models (second (connection {:dir dir}))))))
          (is (= "sk-right" ((files dir) "one.key")))
          (is (not (str/includes? ((files dir) "config.edn") "sk-")))
          (let [names ["config.edn" "one.key"]]
            (is (= #{"rw-------"} (into #{} (map #(PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath (io/file dir %)) (make-array LinkOption 0)))) names)))
            ;; The sandbox must never open a directory with these.
            (is (= (map #(str (io/file dir %)) names) (map str (:private-files (config/read-config (str (io/file dir "config.edn")))))))))))))

(deftest another-address-works-with-each-protocol-and-each-kind-of-key
  (doseq [[protocol label header value env way]
          [[:openai-chat "OpenAI Chat" "authorization" nil {} ["No key"]]
           [:openai-responses "OpenAI Responses" "authorization" "Bearer sk-v" {"MINE" "sk-v"} ["A key from" "NOPE" "MINE"]]
           [:anthropic-messages "Anthropic" "x-api-key" "sk-k" {} ["Type a key" "sk-k"]]]]
    (testing label
      (with-service (wants-key header value)
        (fn [{:keys [base-url dir]}]
          (with-known []
            (let [shown (atom [])
                  typed (str/replace base-url #"http://127.0.0.1(:\d+)/v1" "localhost$1/")
                  answers (concat ["Another" typed] way [label "new-2"])]
              (apply converse! {:dir dir :env env :shown shown} answers)
              ;; Enter alone would take the right first choices.
              (doseq [[form answer] (map vector @shown answers) :when (and (:items form) (not= "OpenAI Responses" answer) (not= "A key from" answer))]
                (is (str/starts-with? (:label (first (:items form))) answer)))
              (let [[model connection] (connection {:dir dir :env env})]
                (is (= ["new-2" protocol] [model (:protocol connection)]))
                (is (= 4 (count (provider/models connection))))))))))))

(deftest a-server-without-a-model-list-takes-a-typed-model
  (with-service (constantly [404 "{}"])
    (fn [{:keys [base-url dir]}]
      (with-known []
        (converse! {:dir dir} "Another" base-url "No key" "OpenAI Chat" "mine")
        (is (= "mine" (first (connection {:dir dir}))))))))

(deftest nothing-answers
  (let [dir (.toFile (Files/createTempDirectory "setup" (make-array FileAttribute 0))) shown (atom [])]
    (with-known []
      (is (thrown-with-msg? Exception #"Nothing was saved" (converse! {:dir dir :shown shown} "Another" "localhost:9" :back :back)))
      (is (= ["Address of the service" "No answer from localhost:9. Check the address and try again."] ((juxt :title :problem) (nth @shown 2))))
      (is (empty? (files dir))))))

(deftest escape-goes-back-one-question-and-ends-at-the-first
  (with-service (wants-key "authorization" "Bearer sk-right")
    (fn [{:keys [base-url dir]}]
      (with-known [{:id :one :name "One" :protocol :openai-chat :base-url base-url :key-env "ONE"}]
        (let [shown (atom [])]
          (is (thrown-with-msg? Exception #"Nothing was saved" (converse! {:dir dir :shown shown} "One" "sk-right" :back :back :back)))
          (is (= ["Which service has your model?" "Key for One" "Which model?" "Key for One" "Which service has your model?"] (map :title @shown)))
          (is (empty? (files dir))))))))

(def ^:private own-settings
  ";; mine
{:provider :old ; the proxy
 :model \"old-1\"
 :providers {:old {:protocol :openai-chat :base-url \"ADDRESS\"} ; stays
             :one {:protocol :openai-chat :base-url \"https://example.org/v1\"}}
 :unknown {:x 1}}
")

(deftest settings-that-exist-keep-everything-that-the-person-did-not-change
  (with-service (fn [{:keys [headers] :as request}]
                  (if (headers "x-api-key") ((wants-key "x-api-key" "sk-new") request) [200 models]))
    (fn [{:keys [base-url dir]}]
      (let [text (str/replace own-settings "ADDRESS" base-url)
            file (io/file dir "config.edn")
            now #(config/read-config (str file))]
        (spit file text)
        (with-known [{:id :one :name "One" :protocol :anthropic-messages :base-url base-url :key-env "ONE"}]
          (testing "looking and leaving changes nothing"
            (doseq [answers [[:back] ["Change" "old" :back :back :back] ["Add" "One" "sk-new" "new-2" :back :stop] ["Remove" "Keep" :back]]]
              (try (apply converse! {:dir dir :running :old} answers) (catch clojure.lang.ExceptionInfo e (is (setup/quit? e))))
              (is (= {"config.edn" text} (files dir)))))
          (testing "a service is added under a free name"
            (is (= {:provider :one-2 :model "new-2"} (:use (converse! {:dir dir :running :old} "Add" "One" "sk-new" "new-2" "Yes"))))
            (is (= [:one-2 "sk-new" {:x 1}] [(:provider (now)) ((files dir) "one-2.key") (:unknown (now))]))
            (doseq [part [";; mine" "; the proxy" "; stays"]] (is (str/includes? (slurp file) part))))
          (testing "the model of the service that the chat uses"
            (is (= {:provider :old :model "new-2-mini"} (:use (converse! {:dir dir :running :old} "Change" "old" "new-2-mini"))))
            (is (= [:old "new-2-mini"] ((juxt :provider :model) (config/settings (now) {} {})))))
          (testing "a removed service takes its key with it"
            (converse! {:dir dir :running :old} "Remove" "one-2" "Remove")
            (is (= ["config.edn"] (keys (files dir))))
            (is (= #{:old :one} (set (keys (:providers (now))))))))))))

;; Accounts

(defn- account-service
  "Signs people in as OpenRouter documents it: a code, bound to a verifier, for an API key."
  [state]
  (fn [{:keys [target headers body]}]
    (let [[_ query] (str/split target #"\?" 2)
          {:keys [callback_url code_challenge code_challenge_method] :as asked} (oauth-server/parameters query)]
      (cond
        (str/includes? target "/v1/auth?") (do (swap! state assoc :asked asked)
                                               [302 "" {"Location" (str callback_url "?" (or (:answer @state) (str "code=c1&state=" (:state asked))))}])
        (str/ends-with? target "/v1/auth/keys")
        (let [digest (.digest (MessageDigest/getInstance "SHA-256") (.getBytes ^String (:code_verifier body) "US-ASCII"))]
          (if (and (= "c1" (:code body)) (= "S256" (get-in @state [:asked :code_challenge_method]))
                   (= (get-in @state [:asked :code_challenge]) (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) digest)))
            (do (swap! state assoc :key "sk-given") [200 "{\"key\":\"sk-given\",\"user_id\":null}"])
            [403 "{\"error\":{\"code\":403,\"message\":\"Invalid code or code_verifier\"}}"]))
        (and (:key @state) (= (str "Bearer " (:key @state)) (headers "authorization"))) [200 models]
        :else [401 (str "{\"error\":{\"message\":\"no " (URLDecoder/decode (str (headers "authorization")) "UTF-8") code_challenge code_challenge_method "\"}}")]))))

(defn- browse! [address]
  (oauth-server/request! (:location (oauth-server/request! address))))

(deftest a-sign-in-with-an-account-works-until-the-person-or-the-service-ends-it
  (let [state (atom {})]
    (with-service (account-service state)
      (fn [{:keys [base-url dir]}]
        (with-known [{:id :one :name "One" :protocol :openai-chat :base-url base-url :key-env "ONE"
                      :sign-in {:authorization-endpoint (str base-url "/auth") :token-endpoint (str base-url "/auth/keys") :gives-key? true}}]
          (let [sign-in (fn [& answers] (apply converse! {:dir dir :open-browser! browse!} answers))
                context {:settings {:workspace (str (io/file "src")) :state-dir (io/file dir "state")}}
                profile {:base-url base-url :sign-in :one}
                stored #(filter (fn [^File file] (str/ends-with? (.getName file) ".edn")) (file-seq (io/file dir "state")))]
            (testing "the person declines, or leaves after the sign-in"
              (swap! state assoc :answer "error=access_denied")
              (let [shown (atom [])]
                (is (thrown? Exception (converse! {:dir dir :open-browser! browse! :shown shown} "One" "Sign in" :stop)))
                (is (= "The sign-in was denied in the browser." (:problem (last @shown)))))
              (swap! state assoc :answer "code=c1&state=other")
              (is (thrown? Exception (sign-in "One" "Sign in" :stop)))
              (is (nil? (:key @state)) "an answer with another state gets no key")
              (swap! state dissoc :answer)
              (is (thrown? Exception (sign-in "One" "Sign in" :stop)))
              (is (empty? (files dir)))
              (is (empty? (stored))))
            (sign-in "One" "Sign in" "new-2")
            (let [[model connection] (connection {:dir dir})]
              (is (= "new-2" model))
              (is (= 4 (count (provider/models connection))))
              (is (not (str/includes? (str (files dir)) "sk-given")))
              (is (= ["rw-------"] (map #(PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath ^File %) (make-array LinkOption 0))) (stored))))
              (testing "the service ends it"
                (swap! state assoc :key "sk-other")
                (is (thrown-with-msg? Exception #"You are not signed in to one" (provider/models connection)))
                (is (not (access/signed-in? context :one profile))))
              (testing "the person signs in again, and out"
                (sign-in "Sign in again" "Sign in")
                (is (= 4 (count (provider/models connection))))
                (access/sign-out! context :one profile)
                (is (empty? (stored)))
                (is (thrown-with-msg? Exception #"You are not signed in" (provider/models connection))))
              (testing "another address never gets it"
                (sign-in "Sign in again" "Sign in")
                (is (not (access/signed-in? context :one (assoc profile :base-url "https://example.org/v1"))))))))))))

(deftest a-sign-in-that-ends-is-renewed-before-and-after-the-service-refuses-it
  (let [{:keys [state stop!] :as server} (oauth-server/start! {:lifetime 30 :resource {}})
        dir (.toFile (Files/createTempDirectory "setup" (make-array FileAttribute 0)))
        issuer (:issuer @state)]
    (try
      (with-service (fn [{:keys [headers]}] (if (contains? (into #{} (map #(str "Bearer " %)) (:access @state)) (headers "authorization")) [200 models] [401 "{}"]))
        (fn [{:keys [base-url]}]
          (let [profile {:base-url base-url :protocol :openai-chat
                         :sign-in {:authorization-endpoint (str issuer "/authorize") :token-endpoint (str issuer "/token") :client-id "mine" :scope "read"}}
                settings {:workspace (str (io/file "src")) :state-dir (io/file dir "state") :no-history true :provider :one :profile profile}
                context (access/lasting {:settings settings})
                connection (access/connect settings {})]
            (access/sign-in! (assoc context :open-browser! oauth-server/browse!) :one profile)
            (swap! state assoc :lifetime 3600)
            (is (= 4 (count (provider/models connection))) "it ends within a minute")
            (is (= 1 (:refreshes @state)))
            (provider/models connection)
            (is (= 1 (:refreshes @state)))
            (swap! state assoc :access #{})
            (is (= 4 (count (provider/models connection))) "the service refused it")
            (is (= [2 1] [(:refreshes @state) (:pages @state)]))
            (swap! state assoc :access #{} :refresh "gone")
            (is (thrown-with-msg? Exception #"You are not signed in" (provider/models connection))))))
      (finally (stop!) (run! io/delete-file (reverse (file-seq dir))) server))))
