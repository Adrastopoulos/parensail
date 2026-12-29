(ns parensail.protocol.a2a-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.protocol.a2a :as a2a]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- with-root [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "a2a" (make-array FileAttribute 0))))]
    (try (f root) (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-chat
  "Calls f with an open chat that has an address. Its messages run as turns."
  [root dir options f]
  (let [settings (merge {:workspace (str (doto (io/file root dir) .mkdir)) :state-dir (io/file root "state") :model "m"
                         :interactive? true :background? true :approve (constantly true)} options)
        chat (promise)
        ready (promise)
        event! (fn [{:keys [type id] :as event}]
                 (case type
                   :peer-message (future (session/receive! @chat id))
                   :job-ready (deliver ready event)
                   nil))
        post (a2a/open settings event!)]
    (try
      (let [s (session/open-session (assoc settings :post post :event! event!))]
        (deliver chat s)
        (try (a2a/address! post s) (f s post ready) (finally ((:close! s)))))
      (finally ((:close! post))))))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- post! [{:keys [url token]} headers body]
  (let [request (HttpRequest/newBuilder (URI/create url))]
    (doseq [[k v] (merge {"Authorization" (str "Bearer " token) "A2A-Version" "1.0"} headers) :when v] (.header request k v))
    (with-open [client (HttpClient/newHttpClient)]
      (let [response (.send client (.build (.POST request (HttpRequest$BodyPublishers/ofString (json/write-str body)))) (HttpResponse$BodyHandlers/ofString))]
        [(.statusCode response) (json/read-str (.body response) :key-fn keyword)]))))

(defn- rpc [method params] {:jsonrpc "2.0" :id 1 :method method :params params})
(defn- message [text] {:messageId "m1" :role "ROLE_USER" :parts [{:text text}]})

(deftest one-chat-sends-a-message-and-gets-the-answer-of-the-other
  (with-root
    (fn [root]
      (http/with-provider :openai-chat [(answer "The parser is done.")]
        (fn [connection requests]
          (with-chat root "b" {:connection connection}
            (fn [b _ _]
              (with-chat root "a" {}
                (fn [a _ ready]
                  (let [run #(edn/read-string (session/evaluate! a %))]
                    (is (= [(:id b)] (map :id (run "(peer/list)"))))
                    (let [{:keys [id]} (run (str "(peer/send " (pr-str (:id b)) " \"See https://example.org/secret\")"))]
                      (is (some? (deref ready 10000 nil)))
                      (is (= "The parser is done." (:out (run (str "(job/result " (pr-str id) ")")))))))))
              (let [prompt (:content (peek (get-in @requests [0 :body :messages])))
                    id (second (re-find #"peer/read \"([^\"]+)\"" prompt))]
                (is (str/includes? prompt "not from the user"))
                (is (not (str/includes? prompt "example.org")) "a URL of another agent must not count as typed")
                (is (= "See https://example.org/secret" (:text (edn/read-string (session/evaluate! b (str "(peer/read " (pr-str id) ")"))))))))))))))

(deftest only-a-local-program-with-the-token-can-send
  (with-root
    (fn [root]
      (let [events (atom [])
            settings {:state-dir (io/file root "state")}
            post (a2a/open settings #(swap! events conj %))
            body (rpc "SendMessage" {:message (message "hi")})]
        (try
          (a2a/address! post {:id (str (random-uuid)) :settings {:workspace "/w"}})
          (is (= 401 (first (post! post {"Authorization" "Bearer wrong"} body)) (first (post! post {"Authorization" nil} body))))
          (is (= 403 (first (post! post {"Origin" "https://evil.example"} body))))
          (is (empty? @events))
          (let [[file] (.listFiles (io/file root "state" "peers"))]
            (is (= "rw-------" (PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath ^java.io.File file) (make-array java.nio.file.LinkOption 0))))))
          (finally ((:close! post))))
        (is (empty? (.listFiles (io/file root "state" "peers"))))))))

(deftest the-protocol-answers-with-tasks-and-its-own-error-codes
  (with-root
    (fn [root]
      (let [post (a2a/open {:state-dir (io/file root "state")} identity)
            call (fn [method params] (second (post! post {} (rpc method params))))
            code (comp :code :error)
            now {:returnImmediately true}]
        (try
          (a2a/address! post {:id (str (random-uuid)) :settings {:workspace "/w"}})
          (is (= -32009 (code (second (post! post {"A2A-Version" nil} (rpc "ListTasks" {}))))))
          (is (= -32601 (code (call "Nope" {}))))
          (is (= -32001 (code (call "GetTask" {:id "none"}))))
          (is (= -32004 (code (call "SendStreamingMessage" {}))))
          (is (= -32005 (code (call "SendMessage" {:message (assoc (message "x") :parts [{:url "file:///x"}])}))))
          (is (= -32602 (code (call "SendMessage" {:message (assoc (message "x") :contextId "other")}))))
          (let [send! #(get-in (call "SendMessage" {:message (message %) :configuration now}) [:result :task])
                [one two] [(send! "one") (send! "two")]]
            (is (= "TASK_STATE_SUBMITTED" (get-in one [:status :state])))
            (is (= "TASK_STATE_CANCELED" (get-in (call "CancelTask" {:id (:id one)}) [:result :status :state])))
            (is (nil? (a2a/claim! post (:id one))))
            (is (some? (a2a/claim! post (:id two))))
            (is (nil? (a2a/claim! post (:id two))))
            (is (= -32002 (code (call "CancelTask" {:id (:id two)}))))
            (a2a/finish! post (:id two) :completed "done")
            (is (= "done" (get-in (call "GetTask" {:id (:id two)}) [:result :artifacts 0 :parts 0 :text])))
            (let [{:keys [tasks nextPageToken totalSize]} (:result (call "ListTasks" {:pageSize 1}))]
              (is (= [1 2] [(count tasks) totalSize]))
              (is (= "" (:nextPageToken (:result (call "ListTasks" {:pageSize 1 :pageToken nextPageToken})))))))
          (finally ((:close! post))))))))
