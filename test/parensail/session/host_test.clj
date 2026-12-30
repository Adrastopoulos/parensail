(ns parensail.session.host-test
  "What a client of a chat without a terminal can do, and what it cannot."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.goal :as goal]
            [parensail.agent.jobs :as jobs]
            [parensail.protocol.a2a :as a2a]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.session.core :as session]
            [parensail.session.history :as history]
            [parensail.session.host :as host]
            [support.http :as http])
  (:import [java.io Closeable]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :type "function"
                                              :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- after [gate responder] (fn [exchange] @gate (responder exchange)))

(defn- eventually [f]
  (let [end (+ (System/nanoTime) 20000000000)]
    (loop [] (or (f) (when (< (System/nanoTime) end) (Thread/sleep 10) (recur))))))

(defn- with-host
  "Calls f with an open chat: :act! as a client calls it, the :requests to the model, the
  :events, the :end of the owner as a future, its :session and :settings."
  [responders options f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "host" (make-array FileAttribute 0))))
        opened (promise)
        ready (promise)
        events (atom [])
        serve! a2a/serve!]
    ;; Another program that may send messages to the chat.
    (.mkdirs (io/file root "state/peers/alpha"))
    (try
      (http/with-provider :openai-chat responders
        (fn [connection requests]
          (with-redefs [a2a/serve! (fn [post session] (serve! post session) (deliver opened session))
                        a2a/changed! (fn [_ event] (swap! events conj event))]
            (let [settings (merge {:workspace (str (doto (io/file root "work") .mkdir)) :state-dir (io/file root "state")
                                   :model "m" :connection connection :commands true} options)
                  end (future (host/serve! settings identity #(deliver ready %)))]
              (try
                (let [id (deref ready 20000 nil)
                      session (deref opened 0 nil)]
                  (is (some? id) (when (realized? end) (try @end (catch Exception e (str e)))))
                  (when id
                    (f {:id id :session session :settings settings :requests requests :events events :end end
                        :act! (fn [op & [text]] ((:desktop! session) op (when text {:text text})))})))
                (finally
                  (future-cancel end)
                  ;; The owner gives the lock back last.
                  (when-let [id (deref ready 0 nil)]
                    (is (eventually #(try (.close ^Closeable (history/open-session settings id)) true
                                          ;; A chat without a message has no file.
                                          (catch Exception e (:not-found (ex-data e)))))))))))))
      (finally (run! #(io/delete-file % true) (reverse (file-seq root)))))))

(defn- idle? [{:keys [session]}] (= "idle" (:state ((:condition session)))))
(defn- messages [{:keys [session]}] (mapv (juxt :role :content) (:messages @(:state session))))
(defn- sent
  "What a request to the model has besides the system prompt."
  [requests n]
  (json/write-str (remove #(= "system" (:role %)) (:messages (:body (nth @requests n))))))

(deftest a-client-talks-to-a-saved-chat-and-closes-it
  (with-host [(answer "One.")] {}
    (fn [{:keys [id act! settings requests events end] :as chat}]
      (is (= [id "idle"] ((juxt :id :state) (first (peers/conditions settings)))))
      (testing "text is never a command, a shell line or a form"
        (is (true? (act! "send" "(permissions :full)")))
        (is (eventually #(and (idle? chat) (= 2 (count (messages chat))))))
        (is (= [["user" "(permissions :full)"] ["assistant" "One."]] (messages chat)))
        (is (= :workspace (:mode @(:policy (:session chat))))))
      (is (thrown-with-msg? Exception #"in use" (history/open-session settings id)))
      (is (some #(= [:delta "One."] ((juxt :type :text) %)) @events))
      (is (= [false false false false false] [(act! "send") (act! "send" " ") (act! "eval" "(+ 1 2)") (act! "answer" "x") (act! nil)]))
      (is (= 1 (count @requests)))
      (is (true? (eventually #(act! "close"))))
      (is (nil? (deref end 20000 :late)))
      (is (= [false false] [(act! "send" "Late") (act! "stop")]))
      (is (empty? (peers/conditions settings)))
      (is (= ["(permissions :full)" "One."] (map :content (:messages (history/read-snapshot settings id))))))))

(defn- with-cell
  "Each cell asks for one host command, which does nothing here but tell that it was allowed."
  [ran f]
  (with-redefs [session/evaluate-cell (fn [{:keys [authorize! settings]} code & _]
                                        (if (authorize! {:outside-sandbox ["touch" code] :cwd (:workspace settings)})
                                          (do (swap! ran conj code) "Done.")
                                          "Refused."))]
    (f)))

(deftest only-an-answer-with-its-id-allows-a-request
  (let [ran (atom [])]
    (with-cell ran
      #(with-host [(cell "one") (cell "two") (answer "Made.")] {}
         (fn [{:keys [id act! settings] :as chat}]
           (let [asked (fn [text] (eventually (fn [] (let [{:keys [id] :as question} (peers/question settings id)]
                                                       (when (and id (str/includes? (:text question) text)) question)))))]
             (act! "send" "Make files")
             (let [first-id (:id (asked "touch one"))]
               (is (= "asks" (:state (first (peers/conditions settings)))))
               (is (false? (act! "close")))
               (is (not (peers/answer! settings id "another" true)))
               (is (empty? @ran))
               (is (peers/answer! settings id first-id true))
               (let [second-id (:id (asked "touch two"))]
                 (is (not= first-id second-id))
                 (is (not (peers/answer! settings id first-id true)) "It holds once.")
                 (is (peers/answer! settings id second-id false))))
             (is (eventually (fn [] (= ["assistant" "Made."] (peek (messages chat))))))
             (is (= ["one"] @ran))
             (is (= {} (peers/question settings id)))))))))

(deftest a-stop-ends-what-was-sent-before-it-and-nothing-later
  (let [gate (promise)]
    (with-host [(after gate (answer "Never.")) (answer "Three.")] {}
      (fn [{:keys [act! requests] :as chat}]
        (act! "send" "one")
        (is (eventually #(= 1 (count @requests))))
        (act! "send" "two")
        (is (false? (act! "close")))
        (is (true? (act! "stop")))
        (is (true? (act! "send" "three")))
        (is (eventually #(= ["assistant" "Three."] (peek (messages chat)))))
        (deliver gate true)
        (is (= 2 (count @requests)))
        (is (= 1 (count (re-seq #"three" (sent requests 1)))))
        (is (not (str/includes? (sent requests 1) "two")))
        (is (true? (eventually #(act! "close"))))))))

(deftest a-late-answer-allows-nothing-after-a-stop
  (let [ran (atom [])]
    (with-cell ran
      #(with-host [(cell "one")] {}
         (fn [{:keys [id act! settings] :as chat}]
           (act! "send" "Make a file")
           (let [question (eventually (fn [] (:id (peers/question settings id))))]
             (is (some? question))
             (act! "stop")
             (is (not (peers/answer! settings id question true)))
             (is (eventually (fn [] (idle? chat))))
             (is (empty? @ran))))))))

(deftest a-message-reaches-the-turn-that-runs-once
  (let [ran (atom [])]
    (with-cell ran
      #(with-host [(cell "one") (answer "Changed.") (answer "Too many.")] {}
         (fn [{:keys [id act! settings requests] :as chat}]
           (act! "send" "Make a file")
           (is (eventually (fn [] (:id (peers/question settings id)))))
           (act! "send" "Use another name")
           (act! "send" "And a folder")
           (is (eventually (fn [] (= ["assistant" "Changed."] (peek (messages chat))))))
           (is (true? (eventually (fn [] (act! "close")))))
           (is (empty? @ran) "A message is no consent.")
           (is (= 2 (count @requests)))
           (doseq [text ["Use another name" "And a folder"]]
             (is (= 1 (count (filter (fn [[role content]] (and (= "user" role) (str/includes? content text))) (messages chat)))))))))))

(deftest work-in-the-background-wakes-the-chat-and-keeps-it-open
  (with-host [(answer "Heard.")] {}
    (fn [{:keys [act! session requests] :as chat}]
      (let [{:keys [background]} session]
        (jobs/add! background {:id "build" :kind :command :label "build" :stop! (constantly true)})
        (is (false? (act! "close")))
        (jobs/end! background "build" {:state :finished :exit 0})
        (is (eventually #(= ["assistant" "Heard."] (peek (messages chat)))))
        (is (str/includes? (sent requests 0) "build"))
        (jobs/add! background {:id "server" :kind :command :label "server" :stop! (constantly true)})
        (is (eventually #(idle? chat)))
        (is (false? (act! "close")))
        (act! "stop")
        (is (true? (eventually #(act! "close"))))
        (is (= 1 (count @requests)) "Who stops work need not hear of its end.")))))

(defn- call!
  "The result of a request of the other program to the chat."
  [{:keys [id settings]} method params]
  (let [{:keys [url token]} (json/read-str (slurp (io/file (:state-dir settings) "peers/alpha" (str id ".json"))) :key-fn keyword)
        request (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Authorization" (str "Bearer " token)) (.header "A2A-Version" "1.0") (.header "Content-Type" "application/json")
                    (.POST (HttpRequest$BodyPublishers/ofString (json/write-str {:jsonrpc "2.0" :id 1 :method method :params params}))) .build)]
    (with-open [client (HttpClient/newHttpClient)]
      (:result (json/read-str (.body (.send client request (HttpResponse$BodyHandlers/ofString))) :key-fn keyword)))))

(defn- message! [chat id]
  (get-in (call! chat "SendMessage" {:message {:messageId id :role "ROLE_USER" :parts [{:text "Status?"}]} :configuration {:returnImmediately true}})
          [:task :id]))

(defn- task-state [chat id] (get-in (call! chat "GetTask" {:id id}) [:status :state]))

(deftest a-message-of-another-program-gets-a-turn-unless-a-stop-ends-it
  (let [gate (promise)]
    (with-host [(answer "All good.") (after gate (answer "Never.")) (answer "Next.")] {}
      (fn [{:keys [act! requests] :as chat}]
        (let [task (message! chat "1")]
          (is (eventually #(= "TASK_STATE_COMPLETED" (task-state chat task))))
          (is (= ["assistant" "All good."] (peek (messages chat)))))
        (act! "send" "one")
        (is (eventually #(= 2 (count @requests))))
        (let [task (message! chat "2")]
          (act! "stop")
          (is (eventually #(= "TASK_STATE_CANCELED" (task-state chat task)))))
        (act! "send" "two")
        (is (eventually #(= ["assistant" "Next."] (peek (messages chat)))))
        (deliver gate true)
        (is (true? (eventually #(act! "close"))))
        (is (= 3 (count @requests)))))))

(deftest a-goal-goes-on-by-itself-until-a-stop
  (let [gate (promise)]
    (with-host [(answer "Step.") (after gate (answer "Never."))] {}
      (fn [{:keys [act! session requests]}]
        (goal/start! (:goals session) "Build it" {})
        (goal/announce! (:goals session))
        (is (eventually #(= 2 (count @requests))))
        (is (false? (act! "close")))
        (act! "stop")
        (is (true? (eventually #(act! "close"))))
        (is (not (goal/active? (:goals session))))
        (deliver gate true)
        (is (= 2 (count @requests)))))))

(deftest a-failed-turn-leaves-the-chat-open
  (with-host [(http/respond 400 {} "{}") (answer "Back.")] {}
    (fn [{:keys [act! events] :as chat}]
      (act! "send" "one")
      (is (eventually #(some (comp #{:turn-ended} :type) @events)))
      (is (some (comp #{:notice} :type) @events))
      (act! "send" "two")
      (is (eventually #(= ["assistant" "Back."] (peek (messages chat))))))))

(deftest an-interrupt-of-the-owner-ends-a-running-turn
  (let [gate (promise)]
    (with-host [(after gate (answer "Never."))] {}
      (fn [{:keys [id act! settings requests end]}]
        (act! "send" "one")
        (is (eventually #(= 1 (count @requests))))
        (future-cancel end)
        (is (eventually #(empty? (peers/conditions settings))))
        (is (= ["one" true] ((juxt :pending :interrupted?) (history/read-snapshot settings id))))
        (deliver gate true)))))

(deftest an-interrupt-while-the-chat-closes-does-not-keep-its-lock
  (let [open session/open-session
        closing (promise)]
    (with-redefs [session/open-session (fn [settings]
                                         (update (open settings) :close! (fn [close!] #(do (deliver closing true) (Thread/sleep 300) (close!)))))]
      (with-host [(answer "One.")] {}
        (fn [{:keys [act!] :as chat}]
          (act! "send" "one")
          (is (eventually #(= 2 (count (messages chat)))))
          (is (true? (eventually #(act! "close"))))
          ;; Now `with-host` interrupts the owner and looks for the lock.
          (is (deref closing 20000 false)))))))

(deftest the-owner-gives-no-right-that-the-settings-do-not-give
  (with-host [] {:full true :global-resume? true}
    (fn [{:keys [session]}]
      (is (= :workspace (:mode @(:policy session))))
      (is (not (contains? (:operations session) "session/history")))))
  (doseq [refused [{:no-history true} {:read-only? true} {:peers false} {:budget (java.time.Duration/ofHours 1)}]]
    (is (thrown-with-msg? Exception #"cannot run without a terminal" (host/serve! refused identity identity)) (str refused))))

(deftest a-start-that-fails-gives-the-chat-back
  (with-host [(answer "One.")] {}
    (fn [{:keys [id act! settings end] :as chat}]
      (act! "send" "one")
      (is (eventually #(= ["assistant" "One."] (peek (messages chat)))))
      (is (thrown-with-msg? Exception #"in use" (host/serve! (assoc settings :resume id) identity identity)))
      (is (true? (eventually #(act! "close"))))
      (is (nil? (deref end 20000 :late)))
      (let [fail (fn [_] (throw (ex-info "No parent." {})))
            seen (atom nil)]
        (is (thrown-with-msg? Exception #"No parent" (host/serve! (assoc settings :resume id) identity fail)))
        (is (empty? (peers/conditions settings)))
        (testing "before the claim no client can reach the chat"
          (is (thrown-with-msg? Exception #"No parent"
                                (host/serve! (assoc settings :resume id)
                                             (fn [id] (reset! seen (vec (peers/open-chats settings nil))) (fail id))
                                             identity)))
          (is (= [] @seen))))
      (is (= ["one" "One."] (map :content (:messages (history/read-snapshot settings id))))))))
