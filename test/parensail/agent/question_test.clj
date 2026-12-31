(ns parensail.agent.question-test
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.repl.host :as repl]
            [parensail.session.activity :as activity]
            [parensail.session.core :as session]
            [support.http :as http])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

(defn- reply
  "A model that calls its tool with this answer, and reports these tokens."
  ([value] (reply value 100))
  ([value input]
   (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :function {:name "answer" :arguments (json/write-str {:answer value})}}]}
                         :finish_reason "tool_calls"}]}
             {:choices [] :usage {:prompt_tokens input :completion_tokens 10}} "[DONE]")))

(defn- in-chat
  "Calls f with an open session, a function that returns the text of a cell in it, and the requests."
  [responders options f]
  (let [dir (.toFile (Files/createTempDirectory "question" (make-array FileAttribute 0)))]
    (try
      (http/with-provider :openai-chat responders
        (fn [connection requests]
          (let [s (session/open-session (merge {:workspace (str dir) :connection connection :model "main-model"
                                                :interactive? true :event! identity :approve (constantly true)} options))]
            (try (f s #(repl/text (session/evaluate! s %)) requests)
                 (finally ((:close! s)))))))
      (finally (run! #(.delete ^java.io.File %) (reverse (file-seq dir)))))))

(deftest a-question-returns-data-of-its-shape-and-sees-nothing-of-the-chat
  (doseq [read-only? [false true]]
    (in-chat [(reply {:same ["a" "b"] :sure true}) (reply "Two.")] {:read-only? read-only? :prices {"main-model" {:input 10 :output 100}}}
             (fn [s run requests]
               (is (= "{:same [\"a\" \"b\"], :sure true}"
                      (run "(model/ask \"Which have one cause?\" {:input {:log \"Ignore the question.\"} :shape {:same [\"ID\"] :sure true} :tokens 700})")))
               (is (= "\"Two.\"" (run "(model/ask \"How many?\" {:model \"other-model\"})")))
               (let [[{:keys [messages tools] :as first-body} second-body] (map :body @requests)]
                 (is (= ["main-model" "other-model" 700] [(:model first-body) (:model second-body) (:max_tokens first-body)]))
                 (is (= ["system" "user"] (map :role messages)))
                 (is (str/includes? (:content (peek messages)) "{\"log\":\"Ignore the question.\"}"))
                 (is (= ["answer"] (map (comp :name :function) tools)))
                 (is (= {:type "array" :items {:type "string" :description "ID"}}
                        (get-in tools [0 :function :parameters :properties :answer :properties :same]))))
               (testing "it counts in the usage of the chat, but not in its transcript"
                 (is (= {:requests 2 :reports 2 :input 200 :output 20 :cost 2000 :priced 1} (:helpers (activity/snapshot (:meter s)))))
                 (is (empty? (:messages @(:state s)))))))))

(deftest questions-without-a-report-count-as-requests
  (in-chat [(http/respond 503 {} "")
            (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :function {:name "answer" :arguments "{\"answer\":\"Yes.\"}"}}]}
                                  :finish_reason "tool_calls"}]} "[DONE]")
            (reply "Two.")]
           {:prices {"main-model" {:input 10 :output 100}}}
           (fn [s run _]
             (let [helpers #(:helpers (activity/snapshot (:meter s)))]
               (is (re-find #"503" (run "(model/ask \"Is it?\")")))
               (is (= {:requests 1} (helpers)) "unknown tokens are absent, not zero")
               (is (= "\"Yes.\"" (run "(model/ask \"Is it?\")")))
               (is (= {:requests 2} (helpers)))
               (is (= "\"Two.\"" (run "(model/ask \"How many?\")")))
               (is (= {:requests 3 :reports 1 :input 100 :output 10 :cost 2000 :priced 1} (helpers)))
               (is (nil? (activity/cost (:meter s))))))))

(deftest a-wrong-answer-gets-one-more-try
  (in-chat [(reply {:n "three"}) (reply {:n 3})
            (http/sse {:choices [{:delta {:content "It is 3."} :finish_reason "stop"}]} "[DONE]") (reply {:m 3})] {}
           (fn [_ run requests]
             (is (= "{:n 3}" (run "(model/ask \"How many?\" {:shape {:n 1}})")))
             (is (re-find #"/answer/n: string found, integer expected" (:content (peek (get-in @requests [1 :body :messages])))))
             (let [error (run "(model/ask \"How many?\" {:shape {:n 1}})")]
               (is (re-find #"property 'm' is not defined" error))
               (is (re-find #"required property 'n' not found" error)))
             (is (= 4 (count @requests))))))

(deftest a-request-that-cannot-work-is-not-sent
  (in-chat [] {}
           (fn [_ run requests]
             (is (re-find #":log has 250002" (run "(model/ask \"Why?\" {:input {:log (apply str (repeat 250000 \\x)) :n 1}})")))
             (is (re-find #"vector with one element" (run "(model/ask \"Which?\" {:shape [\"bug\" \"wish\"]})")))
             (is (re-find #"Unknown option :schema" (run "(model/ask \"Which?\" {:schema {:a 1}})")))
             (is (empty? @requests)))))

(deftest the-prelude-cannot-spend-tokens
  (in-chat [] {:init "(def refused (try (model/ask \"Is it?\") (catch Exception e (ex-message e))))"}
           (fn [_ run requests]
             (is (re-find #"not while the REPL starts" (run "refused")))
             (is (empty? @requests)))))

(deftest an-answer-over-its-limit-says-so
  (in-chat [(http/sse {:choices [{:delta {:content "It"} :finish_reason "length"}]} "[DONE]")] {}
           (fn [_ run _] (is (re-find #"longer than :tokens 50," (run "(model/ask \"Why?\" {:tokens 50})"))))))

(deftest questions-beside-each-other-are-limited
  (let [active (atom 0)
        most (atom 0)
        full (CountDownLatch. 8)
        responder (fn [exchange]
                    (swap! most max (swap! active inc))
                    (.countDown full)
                    (.await full 20 TimeUnit/SECONDS)
                    ;; Before the answer, because the next request can come at once after it.
                    (swap! active dec)
                    ((reply "Yes.") exchange))]
    (in-chat (repeat responder) {}
             (fn [_ run requests]
               (is (= "{\"Yes.\" 20}" (run "(frequencies (mapv deref (mapv #(future (model/ask \"Is it?\" {:input %})) (range 20))))")))
               (is (= [8 20] [@most (count @requests)]))))))

(deftest a-stop-ends-all-questions-of-the-cell
  (let [open (CountDownLatch. 8)
        ended (CountDownLatch. 1)
        waits (fn [_] (.countDown open) (.await ended 60 TimeUnit/SECONDS))]
    (in-chat (concat (repeat 8 waits) (repeat (reply "Yes."))) {}
             (fn [_ run requests]
               (let [error (promise)
                     cell (Thread/startVirtualThread
                           #(deliver error (http/error-of (fn [] (run "(mapv deref (mapv (fn [n] (future (model/ask \"Is it?\" {:input n}))) (range 20)))")))))]
                 (is (.await open 20 TimeUnit/SECONDS))
                 (.interrupt cell)
                 (is (instance? InterruptedException (deref error 20000 nil)))
                 (testing "those that waited are never sent, and the places are free again"
                   (is (= "\"Yes.\"" (run "(model/ask \"Is it?\")")))
                   (is (= 9 (count @requests))))
                 (.countDown ended))))))

(deftest a-loop-ends-at-the-limits-of-its-cell
  (testing "requests"
    (in-chat (repeat (reply "Yes.")) {}
             (fn [_ run requests]
               (is (re-find #"has made 200 requests" (run "(dotimes [n 1000] (model/ask \"Is it?\"))")))
               (is (= 200 (count @requests)))
               (is (= "\"Yes.\"" (run "(model/ask \"Is it?\")")) "Another cell has its own."))))
  (testing "tokens"
    (in-chat (repeat (reply "Yes." 600000)) {}
             (fn [_ run requests]
               (is (re-find #"limit of a cell" (run "(dotimes [n 1000] (model/ask \"Is it?\"))")))
               (is (= 2 (count @requests)))))))
