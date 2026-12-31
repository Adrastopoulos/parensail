(ns parensail.agent.compaction-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.compaction :as compaction]
            [parensail.agent.context :as context]
            [parensail.agent.recall :as recall]
            [support.pictures :refer [picture]]
            [support.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- until [f]
  (loop [tries 400] (or (f) (when (pos? tries) (Thread/sleep 5) (recur (dec tries))))))

(defn- exchange [n size]
  [{:role "user" :content (str "Question " n)}
   (with-meta {:role "assistant" :content (str "Looking " n)
               :tool_calls [{:id (str "c" n) :type "function" :function {:name "repl" :arguments "{}"}}]} {:native n})
   {:role "tool" :tool_call_id (str "c" n) :content (.repeat "x" (int size))}
   (with-meta {:role "assistant" :content (str "Answer " n)} {:native n})])

(defn- chat
  "Turns against the window of a chat, without an agent loop."
  [options]
  (let [held (atom nil)]
    {:held held
     :turn (fn [messages]
             (compaction/keep-in-window
              (merge {:messages messages :context #(deref held) :update! #(swap! held %) :job (atom nil)
                      :capacity (constantly 10000) :complete (constantly nil) :summarize (constantly nil) :recall? true}
                     options)))}))

(def ^:private system {:role "system" :content "Be brief."})

(defn- sent [{:keys [compact]} messages] (context/view (into [system] messages) (compact)))

(deftest a-chat-that-fits-is-sent-as-it-is
  (let [messages (into [] (mapcat #(exchange % 100)) (range 5))]
    (is (= (into [system] messages) (sent ((:turn (chat {})) messages) messages)))))

(deftest a-cut-without-notes-keeps-the-words-of-the-user-and-whole-rounds
  (let [messages (conj (into [] (mapcat #(exchange % 1000)) (range 12)) {:role "user" :content "Go on"})
        {:keys [held turn]} (chat {})
        [head base & tail :as first-request] (sent (turn messages) messages)]
    (is (= system head))
    (is (str/includes? (:content base) "[1] user: Question 0"))
    (is (str/includes? (:content base) "[4] assistant: Answer 0"))
    (is (str/includes? (:content base) "session/recall"))
    (is (= (take-last (count tail) messages) tail))
    (is (not= "tool" (:role (first tail))))
    (is (empty? (keep meta tail)) "Reasoning is valid only behind the messages that produced it.")
    (testing "later requests only grow"
      (let [more (into messages (exchange 12 1000))
            request (sent (turn more) more)]
        (is (= first-request (subvec request 0 (count first-request))))
        (is (= [12 12] (keep (comp :native meta) request)))
        (is (= 1 (:cut @held)))))))

(deftest notes-replace-old-messages-at-the-next-turn-and-an-earlier-cut-gets-them-too
  (let [asked (promise) go (promise)
        {:keys [held turn]} (chat {:summarize (fn [_ messages] (deliver asked messages) @go {:content "We chose SQLite."})})
        messages (into [] (mapcat #(exchange % 1000)) (range 9))
        {:keys [complete] :as now} (turn messages)
        request (sent now messages)]
    (complete nil request)
    (is (= request (pop (deref asked 2000 nil))) "The notes use the cached start of the chat.")
    (is (= request (sent now messages)) "Nobody waits for the notes.")
    (deliver go true)
    (is (until #(:next @held)))
    (is (= request (sent now messages)) "They wait for the next turn.")
    (let [more (conj messages {:role "user" :content "Which database?"})
          [_ base & tail] (sent (turn more) more)]
      (is (str/includes? (:content base) "We chose SQLite."))
      (is (= (peek more) (last tail)))
      (is (nil? (:next @held))))))

(deftest a-cut-in-the-middle-of-the-notes-takes-them-as-soon-as-they-are-ready
  (let [go (promise)
        {:keys [held turn]} (chat {:summarize (fn [_ _] @go {:content "We chose SQLite."})})
        messages (into [] (mapcat #(exchange % 1000)) (range 9))
        {:keys [complete checkpoint!] :as now} (turn messages)
        longer (into messages (mapcat #(exchange % 1000)) (range 9 12))]
    (complete nil (sent now messages))
    (checkpoint! (into [system] longer))
    (is (not (str/includes? (:content (second (sent now longer))) "SQLite")))
    (deliver go true)
    (is (until #(:next @held)))
    (is (str/includes? (:content (second (sent now longer))) "SQLite"))))

(deftest failed-notes-do-not-stop-the-work-or-repeat-with-each-request
  (let [tries (atom 0)
        {:keys [turn]} (chat {:summarize (fn [_ _] (swap! tries inc) (throw (ex-info "No." {})))})
        messages (into [] (mapcat #(exchange % 1000)) (range 9))
        {:keys [complete] :as now} (turn messages)
        request (sent now messages)]
    (dotimes [_ 5] (complete nil request) (Thread/sleep 20))
    (is (= 1 @tries))))

(deftest an-order-of-the-user-is-still-known-after-a-hundred-more-cuts-that-no-notes-tell-of
  (let [order "A chat can never be blocked. Make that provably the case."
        news "Background notification"
        {:keys [held turn]} (chat {:capacity (constantly 204800) :notice? #(= news %)
                                   :summarize (fn [_ _] {:content "Nothing to tell."})})
        round (fn [n] (cond-> (exchange n 40000)
                        (= n 85) (assoc-in [0 :content] order)
                        (odd? (quot n 2)) (assoc-in [0 :content] news)))]
    (loop [n 0, messages [], from nil]
      (let [messages (into messages (round n))
            {:keys [complete] :as now} (turn messages)
            request (sent now messages)
            cuts (:cut @held 0)
            from (or from (when (= n 85) cuts))]
        (complete nil request)
        (if (and from (<= 100 (- cuts from)))
          (do (is (= order (:content (nth messages 340))))
              (is (str/includes? (:content (second request)) (str "[341] user: " order)))
              (is (not (str/includes? (:content (second request)) news)))
              (is (< (context/size request) 204800)))
          (recur (inc n) messages from))))))

(deftest a-long-message-of-the-user-does-not-push-out-the-short-ones
  (let [order "Never use port 80."
        messages (-> [{:role "user" :content "Begin"} {:role "assistant" :content "Yes"}
                      {:role "user" :content order} {:role "assistant" :content "Yes"}]
                     (into (mapcat (fn [n] [{:role "user" :content (.repeat "log " 5000)} {:role "assistant" :content (str "Read " n)}])) (range 12))
                     (conj {:role "user" :content "Go on"}))
        {:keys [turn]} (chat {:capacity (constantly 100000)})
        [_ base] (sent (turn messages) messages)]
    (is (str/includes? (:content base) (str "[3] user: " order)))
    (is (< (count (:content base)) 30000))))

(deftest cuts-that-follow-each-other-too-fast-are-told-once-and-get-no-more-notes
  (let [asked (atom 0) told (atom []) job (atom nil)
        {:keys [held turn]} (chat {:job job :on-cut #(swap! told conj (boolean (:too-often? %)))
                                   :summarize (fn [_ _] (swap! asked inc) {:content "Notes."})})
        work (fn [messages n]
               (let [messages (into messages (exchange n 1000))
                     {:keys [complete] :as now} (turn messages)]
                 (complete nil (sent now messages))
                 (is (until #(nil? @job)))
                 messages))
        messages (reduce work [] (range 100))
        before @asked]
    (is (< 10 (:cut @held)))
    (is (= [false false false true] (take 4 @told)))
    (is (= 1 (count (filter true? @told))))
    (is (<= 1 before 5))
    (testing "after a quiet time the model writes notes again"
      (swap! held update :cuts (partial mapv #(- % (* 21 60 1000))))
      (reduce work messages (range 100 110))
      (is (< before @asked)))))

(deftest a-request-that-the-provider-refuses-as-too-long-is-cut-once-and-sent-again
  ;; The first two are the answers of real endpoints.
  (doseq [error [{:type "invalid_request_error" :message "prompt is too long: 30000 tokens > 20000 maximum"}
                 {:type "invalid_request_error" :code "context_too_large" :message "Your input exceeds the context window of this model."}
                 {:code "context_length_exceeded" :message "Too long."}
                 {:message "This model's maximum context length is 20000 tokens. However, you requested 30000 tokens."}]
          again? [false true]]
    (let [refuse (http/respond 400 {} (json/write-str {:error error}))
          answer (http/sse {:choices [{:delta {:content "Fine."} :finish_reason "stop"}]} "[DONE]")
          notices (atom [])]
      (http/with-provider :openai-chat (concat (repeat 6 answer) [refuse (if again? refuse answer)])
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace "." :model "m" :context-windows {"m" 1000000}
                                         :interactive? true :event! #(when (= :notice (:type %)) (swap! notices conj (:text %)))})
                sent #(:messages (:body (nth @requests %)))]
            (try
              (dotimes [n 6] (session/prompt! s (str "Question " n " " (.repeat "x" 2000))))
              (if again?
                (is (thrown? Exception (session/prompt! s "And now?")))
                (do (session/prompt! s "And now?")
                    (is (= "Fine." (:content (peek (:messages @(:state s))))))))
              (is (= 8 (count @requests)))
              (is (str/starts-with? (:content (second (sent 7))) "Parensail wrote this message"))
              (is (= "And now?" (:content (peek (sent 7)))))
              (is (< (context/size (sent 7)) (context/size (sent 6))))
              (is (empty? @notices) "The shorter request needs no announcement.")
              (finally ((:close! s))))))))))

(deftest a-person-can-have-the-summary-now-with-their-instructions
  (let [answer (fn [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))
        notices (atom [])]
    (http/with-provider :openai-chat [(answer "First.") (answer "Second.") (answer "") (answer "The port is 4711.") (answer "Third.")]
      (fn [connection requests]
        (let [s (session/open-session {:connection connection :workspace "." :model "m" :interactive? true
                                       :context-windows {"m" 1000000}
                                       :event! #(when (= :notice (:type %)) (swap! notices conj %))})
              sent #(:messages (:body (nth @requests %)))
              context #(:context @(:state s))]
          (try
            (is (thrown-with-msg? Exception #"nothing to summarize" (session/compact! s nil)))
            (session/prompt! s "Which port?")
            (session/prompt! s "Why?")
            (is (thrown? Exception (session/compact! s nil)) "the model writes nothing")
            (is (nil? (:text (context))) "a failure changes nothing")
            (session/compact! s "Keep the port.")
            (is (= (sent 1) (vec (take (count (sent 1)) (sent 3)))) "the request has the start that the provider knows")
            (is (str/ends-with? (:content (peek (sent 3))) "Keep the port."))
            (is (thrown-with-msg? Exception #"nothing to summarize" (session/compact! s nil)))
            (is (= 1 (count @notices)) "Only the requested summary that succeeded gets a confirmation.")
            (session/prompt! s "Go on")
            (let [[_ summary & others] (sent 4)]
              (is (str/includes? (:content summary) "The port is 4711."))
              (is (str/includes? (:content summary) "Which port?") "the words of the person stay")
              (is (= ["Second." "Go on"] (map :content others))))
            (is (= 6 (count (:messages @(:state s)))) "the chat itself keeps everything")
            (finally ((:close! s)))))))))

(deftest a-stopped-summary-leaves-the-chat-as-it-was
  (let [asked (promise) go (promise) ended (promise)
        messages (into [] (mapcat #(exchange % 100)) (range 3))
        {:keys [held turn]} (chat {})
        env {:context #(deref held) :update! #(swap! held %) :job (atom nil) :capacity (constantly 10000)
             :summarize (fn [_ _] (deliver asked true) @go {:content "Late."})}
        thread (Thread/startVirtualThread #(deliver ended (try (compaction/cut-now! env nil system messages nil) (catch InterruptedException e e))))]
    @asked
    (.interrupt thread)
    (is (instance? InterruptedException @ended))
    (is (nil? @held))
    (is (= (into [system] messages) (sent (turn messages) messages)))))

;; A whole session

(defn- notes? [{:keys [body]}]
  (str/starts-with? (str (:content (peek (:messages body)))) "This request comes from Parensail"))

(defn- same-start
  "How many characters of a request repeat the one before."
  [before now]
  (transduce (comp (take-while (fn [[a b]] (= a b))) (map (comp count first))) + (map vector before now)))

(deftest over-200-turns-at-a-full-window-the-provider-reads-almost-everything-from-its-cache
  (let [root (.toFile (Files/createTempDirectory "long" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)
        requests (promise)
        reply (fn [exchange]
                (let [{:keys [body] :as request} http/*request*
                      last-message (peek (:messages body))
                      n (count @@requests)
                      ;; Four characters for each token, as in English text.
                      usage {:choices [] :usage {:prompt_tokens (quot (count (json/write-str (:messages body))) 4)}}
                      code (if (re-find #"look" (str (:content last-message)))
                             (str "(file/image \"" (mod n 7) ".png\")")
                             (str "(.repeat \"line " n " \" 300)"))]
                  ((cond
                     (notes? request) (http/sse {:choices [{:delta {:content "Decision: the port is 4711, because 80 was taken."} :finish_reason "stop"}]} usage "[DONE]")
                     (and (= "user" (:role last-message)) (string? (:content last-message)))
                     (http/sse {:choices [{:delta {:reasoning_content (str "Thought " n)
                                                   :tool_calls [{:index 0 :id (str "call" n) :type "function"
                                                                 :function {:name "repl" :arguments (json/write-str {:title "Step" :code code :final false})}}]}
                                           :finish_reason "tool_calls"}]} usage "[DONE]")
                     :else (http/sse {:choices [{:delta {:content (str "Done " n) :reasoning_content "Fine."} :finish_reason "stop"}]} usage "[DONE]"))
                   exchange)))]
    (try
      (doseq [i (range 7)] (io/copy (picture "png" 8 8 (* 1000 i)) (io/file workspace (str i ".png"))))
      (http/with-provider :openai-chat (repeat reply)
        (fn [connection seen]
          (deliver requests seen)
          (let [settings {:connection connection :workspace workspace :model "m" :context-windows {"m" 40000}
                          :save? true :state-dir (io/file root "state") :guidance-dir (io/file root "none")
                          :interactive? true :event! identity}
                open (atom (session/open-session settings))]
            (try
              (dotimes [turn 200]
                (case turn
                  ;; Both change what the system prompt says.
                  60 (session/add-read! @open (str (doto (io/file root "docs") .mkdir)))
                  120 (let [id (:id @open)]
                        ((:close! @open))
                        (reset! open (session/open-session (assoc settings :resume id))))
                  nil)
                (session/prompt! @open (cond (zero? turn) "My rule: never use port 80."
                                             (zero? (mod turn 3)) (str "Please look " turn)
                                             :else (str "Step " turn))))
              (let [all (mapv #(assoc % :parts (into [(json/write-str (:tools (:body %)))] (map json/write-str) (:messages (:body %)))) @seen)
                    work (vec (remove notes? all))
                    sizes (map #(reduce + (map count (:parts %))) work)
                    share (double (/ (reduce + (map #(same-start (:parts %1) (:parts %2)) work (rest work)))
                                     (reduce + (rest sizes))))
                    {:keys [context messages]} @(:state @open)]
                (println "Repeated input over" (count work) "requests:" (format "%.2f%%" (* 100 share)) "· cuts:" (:cut context))
                (is (= 400 (count work)))
                (is (< 2 (:cut context)))
                (is (<= 0.95 share))
                (is (< (apply max sizes) (* 4 40000)))
                (testing "each new image reaches the model"
                  (is (not-any? #(str/includes? % "[ERROR") (mapcat :parts work)))
                  (doseq [[before now] (partition 2 work) :when (re-find #"look" (peek (:parts before)))]
                    (is (str/includes? (peek (:parts now)) ";base64,"))))
                (testing "the first turn is still known, and its exact text is found"
                  (is (str/includes? (nth (:parts (peek work)) 2) "never use port 80"))
                  (is (str/includes? (nth (:parts (peek work)) 2) "the port is 4711"))
                  (is (= "My rule: never use port 80." (:content (recall/lookup messages 1))))))
              (finally ((:close! @open)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
