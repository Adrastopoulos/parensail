(ns parensail.provider.retry-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider :as provider]
            [parensail.provider.http :refer [complete error-of frame respond sse start! with-provider write!]]
            [parensail.provider.turns :refer [prompt protocols text-turn tool-turn]])
  (:import [java.time Instant ZoneOffset ZonedDateTime]
           [java.time.format DateTimeFormatter]))

(defn- patient [connection & waits]
  (assoc connection :retry-waits (vec waits)))

(defn- drop-connection [exchange]
  (start! exchange 200 1000000 {})
  (write! exchange (frame {:type "ping"})))

(defn- refuse [status & {:as headers}]
  (respond status (or headers {}) ""))

(def ^:private passing-errors
  {:openai-chat [{:error {:type "server_error" :message "Busy"}} {:error {:code 502 :message "Busy"}}]
   :openai-responses [{:type "response.failed" :response {:error {:code "rate_limit_exceeded" :message "Busy"}}}
                      {:type "error" :code "server_error" :message "Busy"}]
   :anthropic-messages [{:type "error" :error {:type "overloaded_error" :message "Busy"}}]})

(deftest a-failure-that-can-pass-does-not-end-the-turn
  (doseq [protocol protocols
          [failure responder] (concat (for [status [408 409 429 500 502 503 504 529]] [status (refuse status)])
                                      [["400, but the endpoint says to try again" (refuse 400 "x-should-retry" "true")]
                                       ["dropped connection" drop-connection]
                                       ["early end" (apply sse (take 3 (tool-turn protocol)))]]
                                      (for [event (passing-errors protocol)] [event (sse event)]))]
    (testing [protocol failure]
      (with-provider protocol [responder responder (apply sse (text-turn protocol))]
        (fn [connection requests]
          (let [events (atom [])]
            (is (= {:role "assistant" :content "It is 3."}
                   (complete (patient connection 0 0) prompt :observe #(swap! events conj %))))
            (is (= 3 (count @requests)))
            (is (apply = (map :body @requests)))
            (is (= 2 (count (filter #(= :retry (:type %)) @events))))
            (is (= "Thinking" (:text (last (filter #(#{:retry :status} (:type %)) @events)))))))))))

(deftest a-failure-that-stays-ends-the-turn-at-once
  (doseq [[failure responder] [[400 (refuse 400)] [401 (refuse 401)] [404 (refuse 404)]
                               ["no retry" (refuse 429 "x-should-retry" "false")]
                               ["no credit" (respond 429 {} "{\"error\":{\"code\":\"insufficient_quota\",\"message\":\"Top up\"}}")]
                               ["bad request in the stream" (sse {:error {:type "invalid_request_error" :message "Too long"}})]
                               ["output limit" (sse {:choices [{:delta {:content "It"} :finish_reason "length"}]})]]]
    (testing failure
      (with-provider :openai-chat [responder (apply sse (:openai-chat text-turn))]
        (fn [connection requests]
          (is (some? (error-of #(complete (patient connection 0 0) prompt :until (.plusSeconds (Instant/now) 60)))))
          (is (= 1 (count @requests))))))))

(deftest a-reply-that-was-cut-off-starts-again-and-the-user-learns-why
  (doseq [[protocol events-with-text] {:openai-chat 1 :openai-responses 1 :anthropic-messages 2}]
    (testing protocol
      (with-provider protocol [(apply sse (take events-with-text (text-turn protocol))) (apply sse (text-turn protocol))]
        (fn [connection _]
          (let [shown (atom [])
                reply (complete (patient connection 0) prompt
                                :emit #(swap! shown conj %)
                                :observe #(when (= :retry (:type %)) (swap! shown conj (select-keys % [:shown?]) (:text %))))
                [before [mark text & after]] (split-with string? @shown)]
            (is (= ["It is "] before))
            (is (= {:shown? true} mark))
            (is (re-find #"cut off.*starts again.*disconnected" text))
            (is (= "It is 3." (str/join after) (:content reply)))))))))

(deftest a-refusal-tells-what-to-do
  (doseq [[responder text] [[(refuse 401) "The provider refused the sign-in. Check its API key (HTTP 401)"]
                            [(respond 402 {} "{\"error\":{\"message\":\"Top up\"}}") "The provider account has no credit (HTTP 402): Top up"]
                            [(respond 429 {} "{\"error\":{\"code\":\"insufficient_quota\",\"message\":\"Top up\"}}")
                             "The provider account has no credit (HTTP 429): Top up"]]]
    (with-provider :openai-chat [responder]
      (fn [connection _] (is (= text (ex-message (error-of #(complete connection prompt)))))))))

(deftest a-long-outage-needs-no-person
  (let [failures (repeat 40 (refuse 503))
        answer (apply sse (:openai-chat text-turn))
        run (fn [responders options]
              (with-provider :openai-chat responders
                (fn [connection requests]
                  (let [error (error-of #(apply complete (patient connection 0 0) prompt options))]
                    [(count @requests) (some-> error ex-message)]))))
        in #(.plusSeconds (Instant/now) %)
        date #(.format DateTimeFormatter/RFC_1123_DATE_TIME (ZonedDateTime/ofInstant (in %) ZoneOffset/UTC))]
    (is (= [41 nil] (run (concat failures [answer]) nil)))
    (is (= [41 nil] (run (concat failures [answer]) [:until (in 60)])))
    (testing "a wait that the endpoint asks for"
      (doseq [[asked options expected] [["soon" nil 2] ["0.01" nil 2] [(date -5) nil 2] ["3600" [:until (in 60)] 1]]]
        (is (= expected (first (run [(refuse 429 "Retry-After" asked) answer] options))) (pr-str asked options))))
    (let [start (System/nanoTime)]
      (is (= [2 nil] (run [(refuse 429 "Retry-After" "1") answer] nil)))
      (is (<= 1000000000 (- (System/nanoTime) start))))))

(deftest a-server-error-that-lasts-is-called-doubtful-once-while-the-tries-go-on
  (with-redefs [provider/doubt-ms 0]
    (doseq [[status told] [[503 1] [429 0]]]
      (with-provider :openai-chat (concat (repeat 4 (refuse status)) [(apply sse (:openai-chat text-turn))])
        (fn [connection requests]
          (let [events (atom [])]
            (is (= "It is 3." (:content (complete (patient connection 0) prompt :observe #(swap! events conj %)))))
            (is (= 5 (count @requests)))
            (is (= told (count (filter #(re-find #"may be permanent.*stop the turn" (str (:text %))) @events))) status)))))))

(deftest a-stop-ends-the-wait
  (with-provider :openai-chat [(refuse 429 "Retry-After" "3600")]
    (fn [connection requests]
      (let [waiting (promise) stopped (promise)
            caller (Thread. #(deliver stopped (error-of (fn [] (complete (patient connection 0) prompt
                                                                         :observe (partial deliver waiting))))))]
        (.start caller)
        (is (re-find #"Trying again on \w+ \d\d:\d\d · Provider returned HTTP 429" (str (:text (deref waiting 5000 nil)))))
        (.interrupt caller)
        (is (instance? InterruptedException (deref stopped 2000 nil)))
        (is (= 1 (count @requests)))))))
