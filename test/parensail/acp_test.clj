(ns parensail.acp-test
  "Speaks ACP to a child process over its real stdin and stdout."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.acp :as acp])
  (:import [java.io BufferedReader Writer]
           [java.util.concurrent TimeUnit]))

(def ^:private saved-id "0b9b4c1e-5c0a-4a53-9f0e-0d2f3c1b7a55")

(def ^:private saved-messages
  (let [round (fn [code result]
                [{:role "assistant" :content ""
                  :tool_calls [{:id "repl:0" :type "function"
                                :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                 {:role "tool" :tool_call_id "repl:0" :content result}])]
    (vec (concat [{:role "user" :content "add"}] (round "(+ 1 2)" "3") (round "(+ 3 4)" "7")
                 [{:role "assistant" :content "3 and 7."}]))))

(defn- log [& words]
  (binding [*out* *err*] (println (str/join " " words))))

(defn- open-session [{:keys [workspace resume event! approve]}]
  (when (and resume (not= saved-id resume)) (throw (ex-info "No such file." {:not-found true})))
  (println "a print from Clojure")
  (.println System/out "a print from Java")
  (let [action {:outside-sandbox ["ls" "```\u202e"] :cwd workspace}]
    {:id (or resume (str (random-uuid)))
     :messages (if resume saved-messages [])
     :close! #(log "closed" workspace)
     :prompt! (fn [text]
                (case text
                  "work" (do (event! {:type :status :text "Thinking"})
                             (event! {:type :delta :text "Working "})
                             (event! {:type :delta :text "λ\n"})
                             (event! {:type :cell :id "a" :code "(project/run \"ls\")"})
                             (when-not (approve action)
                               (throw (ex-info "Declined." {:declined true})))
                             (event! {:type :host :action action})
                             (log "ran")
                             (event! {:type :result :id "a" :text "ok"}))
                  "hang" (do (event! {:type :delta :text "started"}) (Thread/sleep 60000))
                  "fail" (throw (ex-info "Provider returned HTTP 503" {}))
                  (event! {:type :delta :text text})))}))

(defn -main [& _]
  (acp/serve! open-session)
  (log "returned")
  (shutdown-agents))

(defn- write! [{:keys [^Writer in]} line]
  (.write in (str line "\n"))
  (.flush in))

(defn- send! [client message]
  (write! client (json/write-str (assoc message :jsonrpc "2.0") :escape-unicode false)))

(defn- receive! [{:keys [^BufferedReader out]}]
  (let [line (deref (future (.readLine out)) 10000 ::silent)]
    (when (= ::silent line) (throw (ex-info "The agent sent nothing for 10 seconds." {})))
    (let [message (json/read-str line :key-fn keyword)]
      (is (= "2.0" (:jsonrpc message)))
      message)))

(defn- until!
  "Returns the messages up to the first one that has the key and value."
  [client k v]
  (loop [messages []]
    (let [message (receive! client)]
      (if (= v (get message k)) (conj messages message) (recur (conj messages message))))))

(defn- request! [client id method params]
  (send! client {:id id :method method :params params})
  (until! client :id id))

(defn- updates [messages]
  (keep (comp :update :params) messages))

(defn- answer! [client permission outcome]
  (send! client {:id (:id permission) :result {:outcome outcome}}))

(defn- open! [client]
  (-> (request! client "new" "session/new" {:cwd (System/getProperty "user.dir") :mcpServers []})
      peek :result :sessionId))

(defn- prompt! [client session text]
  (send! client {:id text :method "session/prompt"
                 :params {:sessionId session :prompt [{:type "text" :text text}]}}))

(defn- with-client
  "Calls f with an initialized client, then closes stdin. Returns the lines of stderr."
  [f]
  (let [^java.util.List command [(str (System/getProperty "java.home") "/bin/java")
                                 "-cp" (System/getProperty "java.class.path")
                                 "clojure.main" "-m" "parensail.acp-test"]
        process (.start (ProcessBuilder. command))
        stderr (future (str/split-lines (slurp (.getErrorStream process))))]
    (try
      (with-open [in (io/writer (.getOutputStream process) :encoding "UTF-8")
                  out (io/reader (.getInputStream process) :encoding "UTF-8")]
        (let [client {:in in :out out}]
          (is (= -32600 (get-in (request! client 0 "session/new" {}) [0 :error :code])))
          (is (= {:protocolVersion 1 :loadSession true}
                 (let [result (:result (peek (request! client 1 "initialize" {:protocolVersion 99})))]
                   {:protocolVersion (:protocolVersion result)
                    :loadSession (get-in result [:agentCapabilities :loadSession])})))
          (f client)
          (.close in)
          (is (.waitFor process 10 TimeUnit/SECONDS))
          (is (zero? (.exitValue process)))
          (is (= "returned" (peek @stderr)))
          @stderr))
      (finally (.destroyForcibly process)))))

(defn- count-line [line lines]
  (count (filter #(str/starts-with? % line) lines)))

(deftest host-actions-run-only-after-the-client-allows-that-request
  (let [stderr
        (with-client
          (fn [client]
            (let [session (open! client)
                  turn (fn [outcome]
                         (prompt! client session "work")
                         (let [before (until! client :method "session/request_permission")]
                           (answer! client {:id "other"} {:outcome "selected" :optionId "allow-once"})
                           (answer! client (peek before) outcome)
                           [before (until! client :id "work")]))]
              (let [[before after] (turn {:outcome "selected" :optionId "allow-once"})
                    [hello lambda cell] (updates before)
                    {:keys [toolCall options]} (:params (peek before))
                    result (last (updates after))]
                (is (= ["Working " "λ\n"] (map (comp :text :content) [hello lambda])))
                (is (= ["tool_call" "in_progress" {:code "(project/run \"ls\")"}]
                       ((juxt :sessionUpdate :status :rawInput) cell)))
                (is (= ["allow_once" "reject_once"] (map :kind options)))
                (is (= ["ls" "```\u202e"] (get-in toolCall [:rawInput :outside-sandbox])))
                (testing "the shown action cannot end its code block or reverse its text"
                  (is (re-find #"(?s)\n````clojure\n.*```\\u202e.*\n````$"
                               (get-in (peek (:content toolCall)) [:content :text]))))
                (is (= [(:toolCallId cell) "completed"]
                       [(:toolCallId toolCall) (:status result)]))
                (is (= ["Cell" "Host request" "Result"]
                       (map #(re-find #"^[^:]+" (get-in % [:content :text])) (:content result))))
                (is (str/includes? (get-in (peek (:content result)) [:content :text]) "ok"))
                (is (= {:stopReason "end_turn"} (:result (peek after)))))
              (doseq [outcome [{:outcome "selected" :optionId "reject-once"}
                               {:outcome "selected" :optionId "allow-always"}
                               {:outcome "cancelled"}
                               "allow-once"]
                      :let [[_ after] (turn outcome)]]
                (is (= "failed" (:status (last (updates after)))))
                (is (= {:stopReason "cancelled"} (:result (peek after))))))))]
    (is (= 1 (count-line "ran" stderr)))))

(deftest cancel-stops-only-the-turn-and-the-session-still-works
  (let [stderr
        (with-client
          (fn [client]
            (let [session (open! client)
                  cancel! #(send! client {:method "session/cancel" :params {:sessionId session}})]
              (testing "while busy"
                (prompt! client session "hang")
                (until! client :method "session/update")
                (is (= -32600 (get-in (request! client 5 "session/prompt"
                                                {:sessionId session :prompt [{:type "text" :text "x"}]})
                                      [0 :error :code])))
                (cancel!)
                (is (= {:stopReason "cancelled"} (:result (peek (until! client :id "hang"))))))
              (testing "before the work starts"
                (prompt! client session "hang")
                (cancel!)
                (is (= {:stopReason "cancelled"} (:result (peek (until! client :id "hang"))))))
              (testing "while a permission is open, and a late answer allows nothing"
                (prompt! client session "work")
                (let [permission (peek (until! client :method "session/request_permission"))]
                  (cancel!)
                  (is (= {:stopReason "cancelled"} (:result (peek (until! client :id "work")))))
                  (answer! client permission {:outcome "selected" :optionId "allow-once"})))
              (testing "after the turn"
                (cancel!)
                (prompt! client session "/repl (+ 1 2)")
                (let [[{:keys [params]} reply] (until! client :id "/repl (+ 1 2)")]
                  (is (= "/repl (+ 1 2)" (get-in params [:update :content :text])))
                  (is (= {:stopReason "end_turn"} (:result reply)))))
              (testing "a session that closes stops its turn"
                (prompt! client session "hang")
                (until! client :method "session/update")
                (send! client {:id 6 :method "session/close" :params {:sessionId session}})
                (is (= #{{:stopReason "cancelled"} {}}
                       (set (map :result [(receive! client) (receive! client)]))))
                (is (= -32002 (get-in (request! client 7 "session/prompt" {:sessionId session})
                                      [0 :error :code]))))
              ;; The end of stdin finds one session at work and one that waits for the user.
              (prompt! client (open! client) "hang")
              (until! client :method "session/update")
              (prompt! client (open! client) "work")
              (until! client :method "session/request_permission"))))]
    (is (zero? (count-line "ran" stderr)))
    (is (= 3 (count-line "closed" stderr)))))

(deftest load-replays-the-whole-conversation-before-it-replies
  (with-client
    (fn [client]
      (let [params {:sessionId saved-id :cwd (System/getProperty "user.dir") :mcpServers []}
            messages (request! client 2 "session/load" params)
            shown (updates messages)
            [first-call _ second-call _] (filter :toolCallId shown)]
        (is (= ["user_message_chunk" "tool_call" "tool_call_update" "tool_call" "tool_call_update"
                "agent_message_chunk"]
               (map :sessionUpdate shown)))
        (is (= [{:code "(+ 1 2)"} {:code "(+ 3 4)"}] (map :rawInput [first-call second-call])))
        (is (not= (:toolCallId first-call) (:toolCallId second-call)))
        (is (= {:id 2 :jsonrpc "2.0" :result {}} (peek messages)))
        (is (= -32600 (get-in (peek (request! client 3 "session/load" params)) [:error :code])))
        (is (= {:code -32002 :message "Unknown session." :data {:sessionId "../../etc"}}
               (:error (peek (request! client 4 "session/load" (assoc params :sessionId "../../etc"))))))
        (is (= -32002 (get-in (peek (request! client 5 "session/load"
                                              (assoc params :sessionId (str (random-uuid)))))
                              [:error :code])))))))

(deftest invalid-requests-get-errors-and-the-connection-continues
  (with-client
    (fn [client]
      (let [cwd (System/getProperty "user.dir")
            session (open! client)
            error (fn [method params] (:error (peek (request! client 9 method params))))]
        (doseq [[line code] {"{\"jsonrpc\":" -32700
                             "[]" -32600
                             "{\"id\":1,\"method\":\"initialize\"}" -32600}]
          (write! client line)
          (is (= code (get-in (receive! client) [:error :code]))))
        (is (= -32601 (:code (error "session/list" {}))))
        (doseq [params [{:cwd "." :mcpServers []}
                        {:cwd (str cwd "/deps.edn") :mcpServers []}
                        {:cwd cwd :mcpServers [{:name "x" :command "/bin/x" :args []
                                                :env [{:name "KEY" :value "hunter2"}]}]}
                        {:cwd cwd :mcpServers [] :additionalDirectories ["/"]}]
                :let [{:keys [code message]} (error "session/new" params)]]
          (is (= -32602 code))
          (is (not (str/includes? message "hunter2"))))
        (doseq [prompt [nil "text" [] [{:type "text" :text " "}] [{:type "text" :text 1}]
                        [{:type "text" :text "see"} {:type "image" :data "" :mimeType "image/png"}]]]
          (is (= -32602 (:code (error "session/prompt" {:sessionId session :prompt prompt})))))
        (prompt! client session "fail")
        (is (= {:code -32603 :message "Provider returned HTTP 503"}
               (:error (peek (until! client :id "fail")))))
        (let [[{:keys [params]}] (request! client 10 "session/prompt"
                                           {:sessionId session
                                            :prompt [{:type "text" :text "Read"}
                                                     {:type "resource_link" :name "deps.edn"
                                                      :uri "file:///w/deps.edn"}]})]
          (is (= "Read\n[deps.edn](file:///w/deps.edn)" (get-in params [:update :content :text]))))))))
