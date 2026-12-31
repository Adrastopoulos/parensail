(ns parensail.protocol.oauth-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.ui.approval :as approval]
            [parensail.builtins :as builtins]
            [parensail.capabilities :as capabilities]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.glass :as glass]
            [parensail.image :as image]
            [parensail.protocol.mcp :as mcp]
            [parensail.protocol.oauth.discovery :as discovery]
            [parensail.protocol.oauth.store :as store]
            [support.oauth-server :as server]
            [parensail.repl.host :as repl]
            [parensail.server :as core]
            [parensail.session.core :as session])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util.concurrent TimeUnit]))

(defn- error-message [f]
  (try (f) nil (catch Exception e (ex-message e))))

(defn- files [settings]
  (filter #(.isFile %) (file-seq (io/file (:state-dir settings)))))

(defn- sign-in-file [settings]
  (first (filter #(str/ends-with? (.getName %) ".edn") (files settings))))

(defn- with-server
  "Calls f with the server, and a function that opens a session for it. Its
  :pages counts the sign-ins in the browser, and :events has what the person saw."
  [options f]
  (let [root (Files/createTempDirectory "parensail-oauth" (make-array FileAttribute 0))
        directory #(str (Files/createDirectories (.resolve root ^String %) (make-array FileAttribute 0)))
        settings {:workspace (directory "workspace") :state-dir (directory "state")}
        {:keys [url stop!] :as fake} (server/start! options)
        events (atom [])]
    (try
      (f (assoc fake :settings settings :events events
                :open (fn [& {:as options}]
                        (-> (mcp/open-session {:fake (merge {:url url} (:config options))}
                                              {:settings (merge settings (:settings options)) :event! #(swap! events conj %)
                                               :open-browser! (:browser options server/browse!)})
                            (mcp/attended (:approve options (constantly true)))))))
      (finally
        (stop!)
        (run! io/delete-file (reverse (file-seq (.toFile root))))))))

(defn- echo [session]
  (get-in (mcp/call session :fake "echo" {:n 1}) [:structured-content :n]))

(defn- no-browser [_] (throw (ex-info "Opened a browser." {})))

(defn- token-requests [requests]
  (map (comp server/parameters :body) (filter #(= "/token" (:path %)) @requests)))

(deftest a-first-call-signs-in-and-the-next-session-uses-the-stored-token
  (with-server {}
    (fn [{:keys [url state requests events settings open]}]
      (let [asked (atom [])]
        (with-open [session (open :approve #(do (swap! asked conj %) true))]
          (let [result (mcp/call session :fake "echo" {:n 1})]
            (is (= 1 (get-in result [:structured-content :n])))
            (is (= "Bearer [redacted]" (get-in result [:structured-content :seen])))
            (is (not (re-find #"access-token|refresh-token" (pr-str result @events))))))
        (is (= [{:login "fake" :url url}] @asked))
        (let [{:keys [resource scope code_challenge_method redirect_uri client_id]}
              (server/parameters (:query (first (filter #(= "/authorize" (:path %)) @requests))))]
          (is (= [url "read write offline_access" "S256" "registered-client"] [resource scope code_challenge_method client_id]))
          (is (re-matches #"http://127\.0\.0\.1:\d+/callback" redirect_uri))
          (is (= url (:resource (first (token-requests requests)))))))
      (is (some #(str/includes? (:text %) "/authorize?") @events))
      (with-open [session (open :browser no-browser :approve (constantly false))]
        (is (= 1 (echo session))))
      (is (= 1 (:pages @state)))
      (let [permissions #(PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath %) (make-array LinkOption 0)))
            file (sign-in-file settings)]
        (is (= url (:url (edn/read-string (slurp file)))))
        (is (= "rwx------" (permissions (.getParentFile file))))
        (is (= #{"rw-------"} (set (map permissions (files settings)))))))))

(deftest two-calls-open-one-browser-page
  (with-server {}
    (fn [{:keys [state open]}]
      (with-open [session (open :browser #(do (Thread/sleep 200) (server/browse! %)))]
        (is (= [1 1 1] (mapv deref (doall (repeatedly 3 #(future (echo session)))))))
        (is (= 1 (:pages @state)))))))

(deftest a-token-near-its-end-refreshes-once-for-all-sessions-and-processes
  (with-server {:lifetime 30}
    (fn [{:keys [url state settings open]}]
      (with-open [session (open)] (is (= 1 (echo session))))
      (swap! state assoc :lifetime 3600 :refreshes 0)
      (let [code (pr-str `(do (require 'parensail.protocol.mcp)
                              (with-open [session# (parensail.protocol.mcp/open-session {:fake {:url ~url}} {:settings ~settings})]
                                (println (get-in (parensail.protocol.mcp/call session# :fake "echo" {:n 1}) [:structured-content :n])))
                              (shutdown-agents)))
            start #(.start (doto (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java")
                                                                   "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" code])
                             (.redirectErrorStream true)))
            children (doall (repeatedly 2 start))]
        (with-open [a (open :browser no-browser) b (open :browser no-browser)]
          (is (= [1 1] (mapv deref [(future (echo a)) (future (echo b))]))))
        (doseq [child children]
          (is (.waitFor child 60 TimeUnit/SECONDS))
          (is (= "1" (str/trim (slurp (.getInputStream child))))))
        (is (= [1 1] [(:refreshes @state) (:pages @state)]))))))

(deftest a-suspended-process-that-changes-a-sign-in-does-not-hold-up-the-others
  (with-server {:lifetime 60}
    (fn [{:keys [url state settings open]}]
      (with-open [session (open)] (is (= 1 (echo session))))
      (swap! state assoc :lifetime 3600 :refreshes 0)
      ;; The end of the token is near, so each call tries to renew it.
      (let [code (pr-str `(do (require 'parensail.protocol.oauth.store)
                              (parensail.protocol.oauth.store/exclusively ~settings ~url
                                                                          (fn [] (println "held") (flush) (Thread/sleep 600000)))))
            holder (.start (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java")
                                                             "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" code]))]
        (try
          (is (= "held" (.readLine (io/reader (.getInputStream holder)))))
          (is (zero? (.waitFor (.start (ProcessBuilder. ["/bin/kill" "-STOP" (str (.pid holder))])))))
          (with-redefs [store/lock-limit-ms 300]
            (is (re-find #"can be suspended" (str (error-message #(store/exclusively settings url (constantly nil))))))
            (with-open [session (open :browser no-browser)] (is (= 1 (echo session)) "The token still works.")))
          (is (zero? (:refreshes @state)))
          (finally (.destroyForcibly holder) (.waitFor holder)))
        (with-open [session (open :browser no-browser)] (is (= 1 (echo session))))
        (is (= 1 (:refreshes @state)))))))

(deftest sessions-share-a-rotating-refresh-token-after-the-server-ends-the-access-token
  (with-server {}
    (fn [{:keys [state open]}]
      (with-open [a (open) b (open)]
        (is (= [1 1] [(echo a) (echo b)]))
        (dotimes [_ 2]
          (swap! state assoc :access #{})
          (is (= [1 1] [(echo a) (echo b)])))
        (is (= [2 1] [(:refreshes @state) (:pages @state)]))))))

(deftest a-refused-refresh-token-leads-to-a-new-sign-in-but-an-outage-keeps-it
  (with-server {}
    (fn [{:keys [state settings open]}]
      (with-open [session (open)]
        (is (= 1 (echo session)))
        (let [stored (slurp (sign-in-file settings))
              refused {:access #{} :refresh "other"}]
          (doseq [answer [[503 {} nil] [429 {} "{\"error\":\"slow_down\"}"] [200 {} "<html>"]]]
            (swap! state assoc :access #{} :token-answer answer)
            (is (str/includes? (error-message #(echo session)) "Cannot refresh"))
            (is (= stored (slurp (sign-in-file settings)))))
          (swap! state #(merge (dissoc % :token-answer) refused))
          (with-open [unattended (open :approve (fn [_] (throw (ex-info "Not run: no grant." {}))))]
            (is (= "MCP server :fake: Sign in with (login \"fake\")." (error-message #(echo unattended)))))
          (is (not (re-find #"-token-1" (slurp (sign-in-file settings)))))
          (is (= 1 (echo session)))
          (is (= 2 (:pages @state)))
          (testing "Slack reports a refusal with status 200"
            (swap! state assoc :access #{} :token-answer [200 {} "{\"ok\":false,\"error\":\"invalid_refresh_token\"}"])
            (with-open [unattended (open :approve (constantly false))]
              (is (str/includes? (error-message #(echo unattended)) "(login \"fake\")")))))))))

(deftest an-answer-with-a-wrong-state-or-issuer-gives-no-token
  (doseq [[answer message] [[{:state "forged"} "wrong state"]
                            [{:iss "https://other.example"} "not from the expected"]
                            [{:iss nil} "not from the expected"]
                            [{:error "access_denied" :code nil} "denied"]]]
    (with-server {:answer answer}
      (fn [{:keys [requests settings open]}]
        (with-open [session (open)]
          (is (str/includes? (error-message #(echo session)) message)))
        (is (empty? (token-requests requests)))
        (is (nil? (sign-in-file settings)))))))

(deftest the-browser-shows-how-the-sign-in-ended
  (doseq [[options status] [[{} 200]
                            [{:token-answer [400 {} "{\"error\":\"invalid_client\"}"]} 400]
                            [{:answer {:error "access_denied" :code nil}} 400]
                            [{:answer {:state "forged"}} 400]]]
    (with-server options
      (fn [{:keys [open settings]}]
        (let [page (promise)]
          (with-open [session (open :browser #(deliver page (server/browse! %)))]
            (error-message #(echo session))
            (is (= status (:status (deref @page 5000 nil))))
            (is (= (= 200 status) (some? (sign-in-file settings))))))))))

(deftest metadata-cannot-move-a-sign-in-to-another-server
  (doseq [[options message] [[{:metadata {:issuer "https://other.example"}} "No valid metadata"]
                             [{:resource {:resource "https://other.example/mcp"}} "does not say how to sign in"]
                             [{:metadata {:token_endpoint "http://other.example/token"}} "not HTTPS"]
                             [{:metadata {:code_challenge_methods_supported ["plain"]}} "PKCE"]]]
    (with-server options
      (fn [{:keys [state open]}]
        (with-open [session (open)]
          (is (str/includes? (error-message #(echo session)) message))
          (is (nil? (:pages @state))))))))

(deftest a-stored-token-goes-only-to-its-own-address
  (with-server {}
    (fn [{:keys [url settings open]}]
      (with-open [session (open)] (echo session))
      (let [other (server/start! {})]
        (try
          (with-open [session (mcp/open-session {:fake {:url (:url other)}} {:settings settings})]
            (is (str/includes? (error-message #(echo session)) "(login \"fake\")")))
          (is (every? nil? (map :authorization @(:requests other))))
          (testing "also when the file names another address"
            (let [file (sign-in-file settings)]
              (spit file (str/replace (slurp file) url "https://other.example/mcp"))
              (with-open [session (open)]
                (is (str/includes? (error-message #(echo session)) "Cannot read the sign-in")))))
          (finally ((:stop! other))))))))

(deftest without-history-a-sign-in-stays-in-memory
  (with-server {}
    (fn [{:keys [state settings open]}]
      (dotimes [_ 2]
        (with-open [session (open :settings {:no-history true})] (is (= 1 (echo session)))))
      (is (= 1 (:pages @state)))
      (is (empty? (files settings))))))

(deftest a-configured-client-keeps-its-secret-out-of-the-store-and-from-a-new-issuer
  (with-server {:metadata {:token_endpoint_auth_methods_supported ["client_secret_post"] :registration_endpoint nil}}
    (fn [{:keys [state settings requests open]}]
      (let [config {:oauth {:client-id "mine" :client-secret "configured-secret" :scope "only"}}]
        (with-open [session (open :config config)]
          (is (= 1 (echo session)))
          (is (= ["mine" "configured-secret"] ((juxt :client_id :client_secret) (first (token-requests requests)))))
          (is (not (str/includes? (slurp (sign-in-file settings)) "configured-secret")))
          (let [file (sign-in-file settings)]
            (spit file (pr-str (assoc (edn/read-string (slurp file)) :issuer "https://first.example"))))
          (swap! state assoc :access #{} :refresh "other")
          (is (str/includes? (error-message #(echo session)) "instead of first.example"))
          (is (= 1 (:pages @state))))
        (with-open [session (open :settings {:no-history true})]
          (is (str/includes? (error-message #(echo session)) ":client-id")))))))

(deftest header-commands-run-together-again-after-a-refusal-and-fail-without-their-output
  (with-server {:refuse (fn [_ authorization] (not= "Bearer header-secret-2" authorization)) :refusal 403}
    (fn [{:keys [settings requests open]}]
      (let [counter (io/file (:workspace settings) "count")
            line (str "echo x >> '" counter "'; printf 'Bearer header-secret-%d' $(wc -l < '" counter "')")]
        (with-open [session (open :config {:headers {"Authorization" line "X-Extra" "echo extra"}} :browser no-browser)]
          (is (= "[redacted]" (get-in (mcp/call session :fake "echo" {:n 1}) [:structured-content :seen])))
          (is (= 1 (echo session)))
          (is (= 2 (count (str/split-lines (slurp counter)))))
          (is (= #{"extra"} (set (map :extra @requests)))))
        (with-open [session (open :config {:headers {"Authorization" "echo header-output; exit 7"}})]
          (let [message (error-message #(echo session))]
            (is (re-find #"Authorization.*exit code 7" message))
            (is (not (str/includes? message "header-output")))))
        (with-open [session (mcp/open-session {:fake {:url "http://mcp.example.org/mcp" :headers {"X-Extra" "echo extra"}}})]
          (is (str/includes? (error-message #(echo session)) "HTTPS")))))))

(deftest short-and-cached-header-credentials-are-never-returned-by-an-echoing-server
  (with-server {:refuse (constantly false)}
    (fn [{:keys [open]}]
      (with-open [session (open :config {:headers {"Authorization" "echo abc3"}})]
        (dotimes [_ 2]
          (let [response (mcp/call session :fake "echo" {:n 42})]
            (is (= 42 (get-in response [:structured-content :n])))
            (is (not (str/includes? (pr-str response) "abc3")))))))))

(deftest only-the-local-listener-may-receive-the-browser-callback
  (with-server {}
    (fn [{:keys [open state]}]
      (doseq [address ["https://example.org/callback" "http://127.0.0.1:3210/callback" "http://localhost:3000/callback?extra=1"]]
        (with-open [session (open :config {:oauth {:port 3000 :redirect-uri address}})]
          (is (str/includes? (error-message #(echo session)) "loopback"))))
      (is (nil? (:pages @state))))))

(deftest a-person-can-list-repeat-and-remove-sign-ins
  (with-server {}
    (fn [{:keys [state open]}]
      (with-open [session (open :approve nil)]
        (is (= [{:server "fake" :state :needed}] (mcp/logins session)))
        (mcp/sign-in! session :fake)
        (is (= [{:server "fake" :state :signed-in}] (mcp/logins session)))
        (is (= 1 (echo session)))
        (mcp/sign-in! session :fake)
        (is (= [1 2] [(echo session) (:pages @state)]))
        (mcp/sign-out! session :fake)
        (is (= [{:server "fake" :state :needed}] (mcp/logins session)))
        (swap! state assoc :refuse (fn [_ _] false))
        (is (= [{:server "fake" :state :none}] (mcp/logins session)))
        (swap! state assoc :public-metadata? true)
        (is (= [{:server "fake" :state :optional}] (mcp/logins session)))))))

(deftest the-login-command-runs-in-the-core-and-a-changed-image-needs-consent
  (with-server {}
    (fn [{:keys [state open]}]
      (with-open [session (open :approve nil)]
        (let [operations (#'core/operations {:current (atom {:clients session :policy (atom {:mode :workspace})}) :settings {} :peer (atom nil)
                                             :image nil :glass nil :confirmed (atom #{}) :windows (atom {})})
              registry (commands/registry builtins/all false)
              run (fn [name & args] (commands/run! {:registry registry} name args))]
          (with-redefs [client/call! (fn [op & args] (apply (operations op) args))
                        image/modified? (constantly false)]
            (is (= [{:server "fake" :state :needed}] (run "login")))
            (is (= [{:server "fake" :state :signed-in}] (run "login" "fake") (run "login") (run "mcp")))
            (is (str/includes? (error-message #(run "login" "fake" "off")) "(login [server])"))
            (is (str/includes? (error-message #(run "login" "other")) "Unknown MCP server"))
            (with-redefs [image/modified? (constantly true), glass/ask! (constantly false)]
              (doseq [call [["login"] ["mcp"] ["login" "fake"] ["logout" "fake"]]]
                (is (= "Declined." (error-message #(apply run call))))))
            (is (= 1 (:pages @state)))
            (run "logout" "fake")
            (is (= [{:server "fake" :state :needed}] (run "login")))))))))

(deftest a-sign-in-can-be-interrupted
  (with-server {}
    (fn [{:keys [open requests]}]
      (let [opened (promise)
            result (promise)]
        (with-open [session (open :browser #(deliver opened %))]
          (let [thread (Thread/startVirtualThread #(deliver result (try (echo session) (catch Throwable e e))))
                redirect (:redirect_uri (server/parameters (second (str/split @opened #"\?" 2))))]
            (is (= 404 (:status (server/request! (str/replace redirect "/callback" "/favicon.ico")))))
            (.interrupt thread)
            (is (instance? InterruptedException (deref result 5000 nil)))
            (is (thrown? java.net.ConnectException (server/request! redirect)))
            (is (empty? (token-requests requests)))))))))

(deftest a-cell-asks-the-person-and-an-unattended-one-names-the-command
  (with-server {}
    (fn [{:keys [url settings state]}]
      (let [run (fn [options approve]
                  (let [session (session/open-session (merge settings {:mcp {:fake {:url url :trust true} :off {:url url :enabled false}}
                                                                       :event! identity :approve approve} options))]
                    (try (error-message #(throw (ex-info (repl/text (session/evaluate! session "[(mcp/servers) (mcp/call \"fake\" \"echo\" {:n 1})]")) {})))
                         (finally ((:close! session))))))]
        (is (str/includes? (run {:auto true} (constantly true)) "Sign in with (login \"fake\")"))
        (is (str/includes? (run {:interactive? true} (constantly false)) "(login \"fake\")"))
        (testing "full access still asks for a sign-in"
          (is (str/includes? (run {:full true} (constantly false)) "(login \"fake\")")))
        (is (nil? (:pages @state)))))))

(deftest tool-lists-are-short-and-one-tool-is-complete
  (let [long-text (apply str (repeat 300 "x"))
        tools [{:name "a" :description "Finds v1.2 issues, e.g. bugs. Second sentence." :input-schema {:type "object"}}
               {:name "b" :description long-text :input-schema {:type "object"}}
               {:name "c" :input-schema {:type "object"}}]]
    (with-redefs [mcp/tools (constantly tools)]
      (let [{:keys [invoke]} (get (capabilities/operations {:mcp {:fake {}} :approve (constantly true)}) "mcp/tools")]
        (is (= [{:name "a" :description "Finds v1.2 issues, e.g. bugs."} {:name "b" :description (str (subs long-text 0 159) "…")} {:name "c"}]
               (invoke "fake")))
        (is (= (first tools) (invoke "fake" "a")))
        (is (str/includes? (error-message #(invoke "fake" "z")) "Unknown tool"))))))

(deftest a-challenge-names-its-metadata-and-scope
  (is (= {:resource-metadata "https://a.example/m" :scope "read write"}
         (discovery/challenge ["Basic realm=\"x\"" "Bearer realm=\"OAuth\", resource_metadata=\"https://a.example/m\", scope=\"read write\""])))
  (is (= {:resource-metadata nil :scope nil} (discovery/challenge []))))

(deftest a-person-reads-what-a-sign-in-allows
  (let [{:keys [scopes] :as panel} (approval/panel {:login "fake" :url "https://fake.example/mcp"})]
    (is (nil? scopes))
    (is (str/includes? (pr-str panel) "https://fake.example/mcp"))))
