(ns parensail.protocol.desktop-test
  "Speaks to the relay over pipes, and once to a child process over its real stdin and
  stdout. The chats are functions of the test."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.protocol.desktop :as desktop])
  (:import [java.io BufferedReader InputStream InputStreamReader OutputStream OutputStreamWriter Writer]
           [java.nio.channels Channels Pipe]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent CountDownLatch LinkedBlockingQueue TimeUnit]))

(def ^:private chat-a "0b9b4c1e-5c0a-4a53-9f0e-0d2f3c1b7a55")
(def ^:private chat-b "1c9b4c1e-5c0a-4a53-9f0e-0d2f3c1b7a55")
(def ^:private owner-1 "aaaaaaaa-5c0a-4a53-9f0e-0d2f3c1b7a55")
(def ^:private owner-2 "bbbbbbbb-5c0a-4a53-9f0e-0d2f3c1b7a55")

(def ^:private address "http://127.0.0.1:4242/")
(def ^:private secret "c2VjcmV0LXNlY3JldC1zZWNyZXQtc2VjcmV0LXNlY3JldA")

(defn- summary [chat]
  {:id chat :workspace "/work" :title "Größe 界" :state "idle" :model nil :jobs 0
   :quietSeconds nil :attachable true})

(defn- view [chat generation cursor]
  (assoc (summary chat) :generation generation :cursor cursor :question nil :activity [] :running nil
         :messages [{:role "user" :text (str "message " cursor) :id "m1" :failed false}]
         :meter {:input 12}))

(defn- host
  "Chats whose views the test changes in the atom :views. A read with the current
  position waits for a change. :reads gets each read that begins."
  [& chats]
  (let [views (atom (into {} (map (fn [chat] [chat (view chat owner-1 1)])) chats))
        reads (LinkedBlockingQueue.)
        acts (atom [])]
    {:views views :reads reads :acts acts
     :calls {:list! #(mapv summary (keys @views))
             :open! (fn [workspace chat] (assoc (summary (or chat chat-b)) :workspace workspace))
             :view! (fn [chat generation cursor]
                      (.put reads [chat generation cursor])
                      (let [changed (promise)
                            look #(let [current (or (get @views chat) (throw (ex-info "This chat is closed." {})))]
                                    (when (not= [generation cursor] ((juxt :generation :cursor) current)) current))]
                        (add-watch views changed (fn [& _] (deliver changed true)))
                        (try (or (look) (do (deref changed 20000 nil) (look)))
                             (finally (remove-watch views changed)))))
             :act! (fn [chat op fields] (swap! acts conj [chat op fields]) true)}}))

(defn- client [^InputStream from ^OutputStream to]
  (let [received (LinkedBlockingQueue.)
        lines (BufferedReader. (InputStreamReader. from StandardCharsets/UTF_8))]
    (Thread/startVirtualThread
     #(do (doseq [line (line-seq lines)] (.put received (json/read-str line :key-fn keyword)))
          (.put received ::end)))
    {:to (OutputStreamWriter. to StandardCharsets/UTF_8) :received received}))

(defn- write! [{:keys [^Writer to]} line]
  (.write to (str line "\n"))
  (.flush to))

(defn- take! [^LinkedBlockingQueue queue]
  (or (.poll queue 30 TimeUnit/SECONDS) (throw (ex-info "Nothing came for 30 seconds." {}))))

(defn- receive! [{:keys [received]}] (take! received))

(defn- request! [client request]
  (write! client (json/write-str request))
  (receive! client))

(defn- with-client
  "Calls f with a client, then ends its input. Returns what the client got after that."
  [calls f]
  (let [in (Pipe/open) out (Pipe/open)
        client (client (Channels/newInputStream (.source out)) (Channels/newOutputStream (.sink in)))
        served (future
                 (with-open [reader (InputStreamReader. (Channels/newInputStream (.source in)) StandardCharsets/UTF_8)
                             writer (OutputStreamWriter. (Channels/newOutputStream (.sink out)) StandardCharsets/UTF_8)]
                   (binding [*in* reader *out* writer] (desktop/serve! calls)))
                 :returned)]
    (try (f client)
         (finally (.close ^Writer (:to client))))
    (is (= :returned (deref served 40000 :hangs)))
    (vec (take-while #(not= ::end %) (repeatedly #(receive! client))))))

(defn -main [& _]
  (desktop/serve!
   {:list! (fn []
             (println "a print from Clojure")
             (.println System/out "a print from Java")
             [(assoc (summary chat-a) :url address :secret secret :messages [{:text "private"}])])}))

(deftest a-client-process-gets-only-protocol-lines-and-no-secret-of-a-chat
  (let [^java.util.List command [(str (System/getProperty "java.home") "/bin/java")
                                 "-cp" (System/getProperty "java.class.path")
                                 "clojure.main" "-m" "parensail.protocol.desktop-test"]
        builder (doto (ProcessBuilder. command) (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD))
        _ (.put (.environment builder) "LC_ALL" "C")
        process (.start builder)]
    (try
      (let [client (client (.getInputStream process) (.getOutputStream process))]
        (is (= {:id "é1" :result [(summary chat-a)]} (request! client {:id "é1" :op "list"})))
        (.close ^Writer (:to client))
        (is (= ::end (receive! client)))
        (is (.waitFor process 30 TimeUnit/SECONDS))
        (is (zero? (.exitValue process))))
      (finally (.destroyForcibly process)))))

(deftest a-watch-starts-with-a-snapshot-and-then-sends-each-newer-one-once
  (let [{:keys [views reads calls]} (host chat-a chat-b)]
    (is (= []
           (with-client calls
             (fn [client]
               (testing "a client that comes back with the current position does not wait"
                 (is (= {:id "1" :result (view chat-a owner-1 1)}
                        (request! client {:id "1" :op "watch" :chat chat-a :generation owner-1 :cursor 1}))))
               (is (= [chat-a nil nil] (take! reads)))
               (is (= [chat-a owner-1 1] (take! reads)))
               (testing "another chat stays silent"
                 (swap! views assoc chat-b (view chat-b owner-1 2)))
               (swap! views assoc chat-a (view chat-a owner-1 2))
               (is (= {:event "update" :chat chat-a :generation owner-1 :cursor 2 :view (view chat-a owner-1 2)}
                      (receive! client)))
               (testing "a new owner starts its own count"
                 (swap! views assoc chat-a (view chat-a owner-2 0))
                 (is (= [owner-2 0] ((juxt :generation :cursor) (receive! client)))))))))))

(deftest a-failed-watch-cannot-silently-attach-to-another-owner
  (doseq [failure [(view chat-b owner-1 9) (ex-info "This chat is closed." {})]]
    (let [{:keys [views calls]} (host chat-a)
          answers (LinkedBlockingQueue. [(view chat-a owner-1 5) (view chat-a owner-1 4) failure])
          view! (fn [chat generation cursor]
                  (if-let [answer (.poll answers)]
                    (if (instance? Exception answer) (throw answer) answer)
                    ((:view! calls) chat generation cursor)))]
      (reset! views {chat-a (view chat-a owner-2 1)})
      (is (= []
             (with-client (assoc calls :view! view!)
               (fn [client]
                 (is (= 5 (:cursor (:result (request! client {:id "1" :op "watch" :chat chat-a})))))
                 (is (= {:event "unavailable" :chat chat-a :generation owner-1} (receive! client)))
                 (is (= (view chat-a owner-2 1) (:result (request! client {:id "2" :op "watch" :chat chat-a})))))))))))

(deftest a-switch-drops-the-late-answer-for-the-previous-chat
  (let [{:keys [views calls]} (host chat-a chat-b)
        reading (promise) release (CountDownLatch. 1) returned (promise)
        ;; This read ignores the interrupt, like a call that cannot be stopped.
        view! (fn [chat generation cursor]
                (if (and (= chat-a chat) generation)
                  (do (deliver reading true)
                      (loop []
                        (when-not (try (.await release 30 TimeUnit/SECONDS) (catch InterruptedException _ false))
                          (recur)))
                      (deliver returned true)
                      (view chat-a owner-1 2))
                  ((:view! calls) chat generation cursor)))]
    (is (= []
           (with-client (assoc calls :view! view!)
             (fn [client]
               (request! client {:id "1" :op "watch" :chat chat-a})
               (is (true? (deref reading 30000 nil)))
               (testing "a long read does not hold up a request"
                 (is (= 2 (count (:result (request! client {:id "2" :op "list"}))))))
               (is (= chat-b (:id (:result (request! client {:id "3" :op "watch" :chat chat-b})))))
               (.countDown release)
               (is (true? (deref returned 30000 nil)))
               (testing "a late unwatch of the previous chat keeps the new watch"
                 (is (= {:id "4" :result true} (request! client {:id "4" :op "unwatch" :chat chat-a}))))
               (swap! views assoc chat-b (view chat-b owner-1 2))
               (is (= [chat-b 2] ((juxt :chat :cursor) (receive! client))))
               (is (= {:id "5" :result true} (request! client {:id "5" :op "unwatch" :chat chat-b})))
               (swap! views assoc chat-b (view chat-b owner-1 3))))))))

(deftest only-a-complete-answer-of-the-person-reaches-a-chat
  (let [{:keys [acts calls]} (host chat-a)
        answer {:op "answer" :chat chat-a :generation owner-1 :question "q1" :allow true}]
    (with-client calls
      (fn [client]
        (doseq [[n wrong] (map-indexed vector
                                       [(dissoc answer :allow) (assoc answer :allow "true") (assoc answer :allow 1)
                                        (assoc answer :allow nil) (dissoc answer :generation) (assoc answer :generation "1-1-1-1-1")
                                        (dissoc answer :question) (assoc answer :chat "../other") (assoc answer :person true)
                                        {:op "send" :chat chat-a :generation owner-1 :text " "}
                                        {:op "send" :chat chat-a :text "no owner"}
                                        {:op "send" :chat chat-a :generation owner-1 :text (str/join (repeat 65537 "a"))}
                                        {:op "stop" :chat chat-a}
                                        {:op "allow" :chat chat-a}])]
          (let [id (str "wrong" n)
                reply (request! client (assoc wrong :id id))]
            (is (= id (:id reply)))
            (is (string? (:error reply)) (pr-str wrong))))
        (is (= [] @acts))
        (is (= {:id "no" :result true} (request! client (assoc answer :id "no" :allow false))))
        (is (= {:id "go" :result true} (request! client {:id "go" :op "send" :chat chat-a :generation owner-1 :text "é\n界"})))
        (testing "a repeated ID does not act again"
          (is (string? (:error (request! client (assoc answer :id "no"))))))))
    (is (= [[chat-a "answer" {:id "no" :generation owner-1 :question "q1" :allow false}]
            [chat-a "send" {:id "go" :generation owner-1 :text "é\n界"}]]
           @acts))))

(deftest a-refused-or-uncertain-action-is-reported-and-not-repeated
  (let [{:keys [acts calls]} (host chat-a)
        act! (fn [chat op {:keys [generation] :as fields}]
               ((:act! calls) chat op fields)
               (cond (not= owner-2 generation) (throw (ex-info (str "Another owner has this chat.\n" address "x " secret) {}))
                     (= "send" op) (throw (java.io.IOException. (str "reset " address)))
                     :else false))
        calls (assoc calls :act! act!)
        ask {:chat chat-a :generation owner-2}]
    (with-client calls
      (fn [client]
        (is (= {:id "1" :error "Another owner has this chat. [address] [hidden]"}
               (request! client {:id "1" :op "stop" :chat chat-a :generation owner-1})))
        (let [{:keys [error]} (request! client (assoc ask :id "2" :op "send" :text "once"))]
          (is (re-find #"unknown whether" error))
          (is (not (str/includes? error "127.0.0.1"))))
        (is (= {:id "3" :result false} (request! client (assoc ask :id "3" :op "answer" :question "q" :allow true))))
        (is (string? (:error (request! client (assoc ask :id "4" :op "stop")))))))
    (testing "a new connection only reads"
      (with-client calls
        (fn [client]
          (is (= chat-a (:id (:result (request! client {:id "1" :op "watch" :chat chat-a :generation owner-1 :cursor 1}))))))))
    (is (= ["1" "2" "3" "4"] (map (comp :id peek) @acts)))))

(deftest the-end-of-the-input-stops-the-long-read-and-finishes-accepted-requests
  (let [{:keys [acts calls]} (host chat-a)
        reading (promise) stopped (promise) opening (promise) release (promise)
        calls (assoc calls
                     :view! (fn [chat generation cursor]
                              (if generation
                                (do (deliver reading true)
                                    (try (Thread/sleep 60000)
                                         (catch InterruptedException e (deliver stopped true) (throw e))))
                                ((:view! calls) chat generation cursor)))
                     :open! (fn [workspace chat]
                              (deliver opening true)
                              (deref release 30000 nil)
                              ((:open! calls) workspace chat)))]
    (is (= [{:id "2" :result (assoc (summary chat-a) :workspace "/new")}
            {:id "3" :result true}]
           (with-client calls
             (fn [client]
               (request! client {:id "1" :op "watch" :chat chat-a})
               (is (true? (deref reading 30000 nil)))
               (write! client (json/write-str {:id "2" :op "open" :workspace "/new" :chat chat-a}))
               (write! client (json/write-str {:id "3" :op "send" :chat chat-a :generation owner-1 :text "last"}))
               (is (true? (deref opening 30000 nil)))
               (.close ^Writer (:to client))
               (is (true? (deref stopped 30000 nil)))
               (deliver release true)))))
    (is (= ["send"] (map second @acts)))))

(deftest a-line-that-is-no-request-gets-an-error-and-the-next-one-still-works
  (with-client (:calls (host chat-a))
    (fn [client]
      (doseq [line ["{\"id\":\"1\",\"op\":" "[]" "{} {}" "{\"op\":\"list\"}" "{\"id\":7,\"op\":\"list\"}"
                    (str/join (repeat 100000 "["))
                    (str "{\"id\":\"1\",\"op\":\"list\"" (str/join (repeat 600000 " ")) "}")]]
        (write! client line)
        (let [reply (receive! client)]
          (is (nil? (:id reply)))
          (is (string? (:error reply)))))
      (write! client "")
      (is (= {:id "1" :result [(summary chat-a)]} (request! client {:id "1" :op "list"})))
      (is (string? (:error (request! client {:id "2" :op "open" :workspace "relative"}))))
      (is (= chat-b (:id (:result (request! client {:id "3" :op "open" :workspace "/new" :chat nil}))))))))
