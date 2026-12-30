(ns parensail.protocol.mcp-test
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.capabilities :as capabilities]
            [parensail.protocol.mcp :as mcp]
            [support.mcp-server :as server])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.lang ProcessHandle]
           [java.net InetSocketAddress]))

(def ^:private java-command
  [(str (System/getProperty "java.home") "/bin/java")
   "-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "support.mcp-server"])

(def ^:private stdio-server
  {:command (first java-command) :args (rest java-command) :env {"DEST" "HOME"}})

(defn- children []
  (with-open [handles (.children (ProcessHandle/current))]
    (set (.toList handles))))

(defn- exits? [pid]
  (let [handle (.orElse (ProcessHandle/of pid) nil)]
    (or (nil? handle) (some? (deref (.onExit handle) 2000 nil)))))

(defn- pid [session server]
  (get-in (mcp/call session server "pid" {}) [:structured-content :pid]))

(defn- error-message [f]
  (try (f) nil (catch Exception e (ex-message e))))

(defn- start-http
  "Serves handle, a function of a request map that returns [status headers body]."
  [handle]
  (let [requests (atom [])
        server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [headers (.getRequestHeaders exchange)
                              request {:method (.getRequestMethod exchange)
                                       :authorization (.getFirst headers "Authorization")
                                       :api-key (.getFirst headers "x-api-key")
                                       :session (.getFirst headers "Mcp-Session-Id")
                                       :body (slurp (.getRequestBody exchange))}
                              _ (swap! requests conj request)
                              [status response-headers ^String body] (handle request)
                              body (.getBytes (or body "") "UTF-8")]
                          (doseq [[k v] response-headers]
                            (.add (.getResponseHeaders exchange) k v))
                          (.sendResponseHeaders ^HttpExchange exchange status
                                                (if (zero? (alength body)) -1 (alength body)))
                          (with-open [out (.getResponseBody exchange)] (.write out body))))))
    (.start server)
    {:url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/custom/path")
     :requests requests
     :stop #(.stop server 0)}))

(defn- mcp-http [{:keys [method body]}]
  (if-not (= "POST" method)
    [(if (= "DELETE" method) 200 405) {} nil]
    (let [message (json/read-str body)
          response (some-> (server/respond message) json/write-str)]
      (case (message "method")
        "initialize" [200 {"Content-Type" "application/json" "Mcp-Session-Id" "s1"} response]
        "tools/call" [200 {"Content-Type" "text/event-stream"} (str "event: message\ndata: " response "\n\n")]
        (if response [200 {"Content-Type" "application/json"} response] [202 {} nil])))))

(deftest stdio-server-starts-on-first-use-keeps-its-process-and-stops-on-close
  (let [before (children)
        session (mcp/open-session {:local stdio-server})]
    (is (= before (children)))
    (is (= 1 (count (set (pmap (fn [_] (pid session :local)) (range 4))))))
    (is (= [{:name "echo" :description "Runs echo"
             :input-schema {:type "object" :properties {"a b" {:type "string"}}}}
            {:name "refuse" :description "Runs refuse"
             :input-schema {:type "object" :properties {"a b" {:type "string"}}}}]
           (mcp/tools session :local)))
    (is (= {:content [{:type "text" :text "{\"a b\":[null,\"\\u00e9\\n\"]}"}]
            :structured-content {"a b" [nil "é\n"]}
            :error? false}
           (mcp/call session :local "echo" {"a b" [nil "é\n"]})))
    (is (= {:content [{:type "text" :text "no"}] :error? true}
           (mcp/call session :local "refuse" {})))
    (let [server-pid (pid session :local)
          hanging (future (error-message #(mcp/call session :local "hang" {})))]
      (.close session)
      (is (exits? server-pid))
      (is (string? (deref hanging 2000 nil))))
    (is (str/includes? (error-message #(mcp/tools session :local)) "closed"))))

(deftest stdio-server-sees-only-basic-and-referenced-environment-variables
  (with-open [session (mcp/open-session {:local stdio-server})]
    (let [env (-> (mcp/call session :local "environment" {}) :structured-content :env)
          names (set (map name (keys env)))
          allowed #{"HOME" "LOGNAME" "PATH" "SHELL" "TERM" "USER" "DEST" "__CF_USER_TEXT_ENCODING"}]
      (is (seq (remove allowed (keys (System/getenv)))))
      (is (empty? (remove allowed names)))
      (is (= (System/getenv "HOME") (:DEST env))))))

(deftest stdio-failures-explain-themselves-without-secrets-and-the-next-call-starts-again
  (with-open [session (mcp/open-session
                       {:local stdio-server
                        :missing {:command "/nonexistent/server" :args ["argument"]}
                        :unset {:command "/bin/cat" :env {"DEST" "PARENSAIL_TEST_UNSET"}}
                        :broken {:command "/bin/sh" :args ["-c" "echo bad option $DEST >&2; exit 2"]
                                 :env {"DEST" "HOME"}}})]
    (is (re-find #":missing.*No such file" (error-message #(mcp/tools session :missing))))
    (is (str/includes? (error-message #(mcp/tools session :unset)) "PARENSAIL_TEST_UNSET"))
    (is (re-find #"(?s)status 2.*bad option \[redacted\]" (error-message #(mcp/tools session :broken))))
    (let [first-pid (pid session :local)
          message (error-message #(mcp/call session :local "crash" {}))]
      (is (re-find #"(?s)status 3.*crashed near \[redacted\]" message))
      (is (not= first-pid (pid session :local))))))

(deftest close-kills-a-server-tree-that-ignores-termination
  (let [session (mcp/open-session
                 {:stubborn {:command "/bin/sh"
                             :args (into ["-c" "trap '' TERM; \"$@\"; exit" "sh"] java-command)}})
        server-pid (pid session :stubborn)]
    (.close session)
    (is (exits? server-pid))))

(deftest http-server-gets-the-token-on-every-request-until-the-session-ends
  (let [{:keys [url requests stop]} (start-http mcp-http)
        session (mcp/open-session {:remote {:url url :token-env "HOME"}})]
    (try
      (is (empty? @requests))
      (is (= ["echo" "refuse"] (map :name (mcp/tools session :remote))))
      (is (= {:n 1} (:structured-content (mcp/call session :remote "echo" {:n 1}))))
      (.close session)
      (is (= #{(str "Bearer " (System/getenv "HOME"))} (set (map :authorization @requests))))
      (is (= {:method "DELETE" :session "s1"} (select-keys (last @requests) [:method :session])))
      (finally (stop)))))

(deftest one-discovery-serves-all-pages-and-schemas-and-only-a-call-asks
  (let [{:keys [url requests stop]} (start-http mcp-http)
        servers {:remote {:url url} :other {:url url}}
        listed #(count (filter (fn [r] (and (= "POST" (:method r)) (= "tools/list" (get (json/read-str (:body r)) "method")))) @requests))]
    (try
      (with-open [clients (mcp/open-session servers)]
        (let [ops (capabilities/operations {:mcp servers :clients clients :approve (constantly false)})
              tools (get-in ops ["mcp/tools" :invoke])
              call (get-in ops ["mcp/call" :invoke])]
          (is (= ["echo" "refuse"] (mapv :name (tools "remote"))))
          (is (= "object" (get-in (tools "remote" "refuse") [:input-schema :type])))
          (is (= "echo" (:name (tools "remote" "echo"))))
          (is (thrown-with-msg? Exception #"declined" (call "remote" "echo" {})))
          (is (= 2 (listed)))
          (is (= 2 (count (tools "remote" {"refresh" true}))))
          (is (= 4 (listed)))))
      (finally (stop)))))

(deftest a-call-with-wrong-arguments-is-neither-asked-about-nor-sent
  (let [find-tool {:name "find" :inputSchema {:type "object" :required ["text"] :properties {:text {:type "string"}}}}
        {:keys [url requests stop]} (start-http (fn [{:keys [body] :as request}]
                                                  (let [{:strs [id method]} (when (seq body) (json/read-str body))]
                                                    (if (= "tools/list" method)
                                                      [200 {"Content-Type" "application/json"} (json/write-str {:jsonrpc "2.0" :id id :result {:tools [find-tool]}})]
                                                      (mcp-http request)))))
        servers {:remote {:url url}}
        asked (atom [])
        sent #(count (filter (fn [{:keys [body]}] (str/includes? body "tools/call")) @requests))]
    (try
      (with-open [clients (mcp/open-session servers)]
        (let [ops (capabilities/operations {:mcp servers :clients clients :approve #(swap! asked conj %)})
              call (get-in ops ["mcp/call" :invoke])]
          (dotimes [_ 2]
            (is (thrown-with-msg? Exception #"(?s)required property 'text'.*Example: \(mcp/call \"remote\" \"find\" \{:text \"text\"\}\)"
                                  (call "remote" "find" {"query" "sail"}))))
          (is (empty? @asked))
          (is (zero? (sent)))))
      (finally (stop)))))

(deftest a-throttled-endpoint-pauses-all-its-tools-without-replaying-the-request
  (let [down? (atom true)
        clock (atom 0)
        notices (atom [])
        {:keys [url requests stop]} (start-http (fn [r]
                                                  (if @down? [429 {"Content-Type" "application/json"} "{}"] (mcp-http r))))
        servers {:remote {:url url} :alias {:url url}}]
    (try
      (with-redefs [mcp/now #(deref clock)]
        (with-open [clients (mcp/open-session servers {:event! #(swap! notices conj %)})]
          (let [ops (capabilities/operations {:mcp servers :clients clients :web {:search {:server :remote :tool "find"}}
                                              :approve (fn [_] (throw (AssertionError. "No permission needed for a blocked server")))})
                tools (get-in ops ["mcp/tools" :invoke])]
            (is (thrown-with-msg? Exception #"429" (tools "remote")))
            (reset! down? false)
            (let [sent (count @requests)]
              (is (pos? sent))
              (doseq [operation [#((get-in ops ["web/search" :invoke]) "term")
                                 #((get-in ops ["mcp/call" :invoke]) "alias" "echo" {})
                                 #(tools "remote" {"refresh" true})]]
                (let [error (try (operation) nil (catch clojure.lang.ExceptionInfo e e))]
                  (is (:not-sent (ex-data error)))
                  (is (nil? (:http-status (ex-data error))))
                  (is (not (str/includes? (str error) "429")))))
              (is (= [:notice] (mapv :type @notices)))
              (is (str/includes? (:text (first @notices)) "429"))
              (reset! clock 60000000000)
              (is (= sent (count @requests)))
              (is (= "refuse" (:name (tools "remote" "refuse"))))))))
      (finally (stop)))))

(deftest a-second-search-server-only-gets-an-approved-query-after-a-real-transport-limit
  (let [mode (atom :limited)
        primary (start-http (fn [{:keys [body] :as request}]
                              (let [{:strs [method id]} (when (seq body) (json/read-str body))]
                                (if (= "tools/call" method)
                                  (case @mode
                                    :limited [429 {} "do not quote the response"]
                                    :refused [403 {} "refused"]
                                    :empty [200 {"Content-Type" "application/json"}
                                            (json/write-str {:jsonrpc "2.0" :id id :result {:content [] :structuredContent {:results []}}})]
                                    :reported [200 {"Content-Type" "application/json"}
                                               (json/write-str {:jsonrpc "2.0" :id id
                                                                :result {:isError true :content [{:type "text" :text "HTTP 429"}]}})])
                                  (mcp-http request)))))
        backup (start-http (fn [{:keys [body] :as request}]
                             (let [{:strs [method id]} (when (seq body) (json/read-str body))]
                               (if (= "tools/call" method)
                                 [200 {"Content-Type" "application/json"}
                                  (json/write-str {:jsonrpc "2.0" :id id :result {:content [] :structuredContent
                                                                                  {:results [{:title "Model 17B" :url "https://example.org/17b"}]}}})]
                                 (mcp-http request)))))
        servers {:first {:url (:url primary)} :second {:url (:url backup)}}
        search {:server :first :tool "search" :arguments {:scope "manuals"}}
        fallback {:server :second :tool "find"}
        approved (atom [])
        notices (atom [])
        calls (fn [source] (keep (fn [{:keys [body]}]
                                   (let [{:strs [method params]} (when (seq body) (json/read-str body))]
                                     (when (= "tools/call" method) params))) @(:requests source)))
        run (fn [clients options permit?]
              (let [ops (capabilities/operations {:mcp servers :clients clients :web options
                                                  :approve (fn [action] (swap! approved conj (:provider action)) (permit? action))})]
                ((get-in ops ["web/search" :invoke]) "model variants")))]
    (try
      (with-open [clients (mcp/open-session servers {:event! #(swap! notices conj %)})]
        (is (thrown-with-msg? Exception #"429" (run clients {:search search} (constantly true))))
        (is (= [:notice] (mapv :type @notices)))
        (is (empty? @(:requests backup)))
        (is (thrown-with-msg? Exception #"Not sent" (mcp/call clients :first "fetch" {})))
        (is (thrown-with-msg? Exception #"declined" (run clients {:search search :fallback fallback} (constantly false))))
        (is (empty? @(:requests backup)))
        (is (= ["Model 17B"] (map :title (run clients {:search search :fallback fallback} (constantly true)))))
        (is (= ["first/search" "second/find" "second/find"] @approved))
        (is (= [{"name" "find" "arguments" {"query" "model variants"}}] (calls backup)))
        (is (= 1 (count (calls primary)))))
      (doseq [outcome [:refused :empty :reported]]
        (reset! mode outcome)
        (with-open [clients (mcp/open-session servers)]
          (let [ask #(run clients {:search search :fallback fallback} (constantly true))]
            (if (= :empty outcome) (is (= [] (ask))) (is (thrown? Exception (ask))))
            (is (= 1 (count (calls backup)))))))
      (finally ((:stop primary)) ((:stop backup))))))

(deftest a-person-can-keep-the-key-of-a-server-in-a-file
  (let [{:keys [url stop requests]} (start-http mcp-http)
        tools #(with-open [session (mcp/open-session {:search {:url url :headers {"x-api-key" %}}})]
                 (count (mcp/tools session :search)))
        file (doto (java.io.File/createTempFile "key" nil) (spit "k-4711\n"))]
    (try
      (is (= 2 (tools (str "cat '" file "'"))))
      (is (= #{"k-4711"} (set (map :api-key @requests))))
      (let [message (error-message #(tools "k-4711"))]
        (is (str/includes? message "a shell line that prints the value"))
        (is (not (str/includes? message "k-4711"))))
      (finally (stop) (.delete file)))))

(deftest a-rate-limit-does-not-send-the-server-body-back-as-instructions
  (let [{:keys [url stop requests]} (start-http
                                     (fn [_] [429 {"Content-Type" "application/json"}
                                              "{\"message\":\"a long untrusted instruction\"}"]))]
    (try
      (with-open [session (mcp/open-session {:search {:url url :api-key-env "HOME"}})]
        (is (empty? @requests))
        (let [message (error-message #(mcp/tools session :search))]
          (is (str/includes? message "429"))
          (is (not (str/includes? message "untrusted instruction"))))
        (is (= (System/getenv "HOME") (:api-key (first @requests))))
        (is (nil? (:authorization (first @requests)))))
      (finally (stop)))))

(deftest http-calls-recover-after-the-server-forgets-its-session
  (let [current (atom 0)
        {:keys [url stop requests]} (start-http
                                     (fn [{:keys [session] :as request}]
                                       (if (and session (not= session (str "s" @current)))
                                         [404 {} nil]
                                         (let [[status headers body] (mcp-http request)]
                                           [status
                                            (cond-> headers
                                              (headers "Mcp-Session-Id")
                                              (assoc "Mcp-Session-Id" (str "s" (swap! current inc))))
                                            body]))))]
    (try
      (with-open [session (mcp/open-session {:remote {:url url}})]
        (is (= 2 (count (mcp/tools session :remote))))
        (swap! current inc)
        (is (string? (error-message #(mcp/tools session :remote))))
        (is (= 2 (count (mcp/tools session :remote))))
        (swap! current inc)
        (is (string? (error-message #(mcp/call session :remote "echo" {:n 9}))))
        (is (= {:n 10} (:structured-content (mcp/call session :remote "echo" {:n 10}))))
        (is (= [9 10] (keep #(when (= "POST" (:method %))
                               (get-in (json/read-str (:body %)) ["params" "arguments" "n"])) @requests))))
      (finally (stop)))))

(deftest tokens-do-not-leave-over-plaintext-redirects-or-errors
  (testing "plaintext"
    (with-open [session (mcp/open-session {:remote {:url "http://mcp.example.org/mcp" :token-env "HOME"}})]
      (is (str/includes? (error-message #(mcp/tools session :remote)) "HTTPS")))
    (with-open [session (mcp/open-session {:remote {:url "http://mcp.example.org/mcp" :api-key-env "HOME"}})]
      (is (str/includes? (error-message #(mcp/tools session :remote)) "HTTPS"))))
  (testing "redirect"
    (let [target (start-http mcp-http)
          source (start-http (fn [_] [307 {"Location" (:url target)} nil]))]
      (try
        (with-open [session (mcp/open-session {:remote {:url (:url source) :token-env "HOME"}})]
          (is (str/includes? (error-message #(mcp/tools session :remote)) "307"))
          (is (empty? @(:requests target))))
        (finally ((:stop source)) ((:stop target))))))
  (testing "error body"
    (let [{:keys [url stop]} (start-http (fn [{:keys [authorization]}]
                                           [500 {"Content-Type" "text/plain"} (str "bad " authorization)]))]
      (try
        (with-open [session (mcp/open-session {:remote {:url url :token-env "HOME"}})]
          (is (str/includes? (error-message #(mcp/tools session :remote)) "bad Bearer [redacted]")))
        (finally (stop))))))
