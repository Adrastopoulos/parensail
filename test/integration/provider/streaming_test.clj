(ns integration.provider.streaming-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider :as provider]
            [support.http :refer [api-key complete error-of frame respond sse
                                  start! with-provider write!]]
            [support.turns :refer [prompt protocols text-turn tool-turn]])
  (:import [java.io IOException]))

(defn- cut-off [& events]
  ;; The connection closes before the promised length arrives.
  (fn [exchange]
    (start! exchange 200 1000000 {})
    (write! exchange (apply str (map frame events)))))

(deftest text-is-shown-while-the-provider-still-writes
  (doseq [protocol protocols]
    (testing protocol
      (let [shown (promise)
            shown-early (promise)
            [before after] (split-at 2 (text-turn protocol))
            responder (fn [exchange]
                        (start! exchange 200 0 {})
                        (write! exchange (apply str (map frame before)))
                        (deliver shown-early (deref shown 5000 false))
                        (write! exchange (apply str (map frame after))))]
        (with-provider protocol [responder]
          (fn [connection _]
            (complete connection prompt :emit (fn [_] (deliver shown true)))
            (is (true? @shown-early))))))))

(deftest interleaved-calls-keep-their-order-and-their-own-arguments
  (let [fragment (fn [i args] {:index i :function {:arguments args}})
        begin (fn [i id] (assoc (fragment i "{\"code\":\"") :id id :function {:name "repl" :arguments "{\"code\":\""}))]
    (with-provider :openai-chat
      [(sse {:choices [{:delta {:tool_calls [(begin 0 "a") (begin 1 "b")]}}]}
            {:choices [{:delta {:tool_calls [(fragment 1 "x\"}") (fragment 0 "(def x 8)\"}")]}}]}
            {:choices [{:finish_reason "tool_calls"}]})]
      (fn [connection _]
        (is (= [["a" "(def x 8)"] ["b" "x"]]
               (for [{:keys [id function]} (:tool_calls (complete connection prompt))]
                 [id (get (json/read-str (:arguments function)) "code")])))))))

(deftest a-call-from-a-cut-off-turn-never-reaches-the-caller
  (let [limit {:openai-chat {:choices [{:finish_reason "length"}]}
               :openai-responses {:type "response.incomplete"
                                  :response {:error nil :incomplete_details {:reason "max_output_tokens"}}}
               :anthropic-messages {:type "message_delta" :delta {:stop_reason "max_tokens"}}}
        finished? #(or (#{"[DONE]"} %) (:finish_reason (first (:choices %)))
                       (#{"response.completed" "message_delta" "message_stop"} (:type %)))]
    (doseq [protocol protocols
            :let [partial-turn (remove finished? (tool-turn protocol))]
            [end responder message] [["clean end" (apply sse partial-turn) #"disconnected"]
                                     ["dropped connection" (apply cut-off partial-turn) #"connection failed"]
                                     ["output limit" (apply sse (concat partial-turn [(limit protocol)])) #"length|max_"]]]
      (testing [protocol end]
        (with-provider protocol [responder]
          (fn [connection _]
            (is (thrown-with-msg? Exception message (complete connection prompt)))))))))

(deftest stream-errors-report-the-provider-message-without-the-credential
  (let [message (str "Overloaded for " api-key)
        errors {:openai-chat {:error {:message message}}
                :openai-responses {:type "response.failed" :response {:error {:code "server_error" :message message}}}
                :anthropic-messages {:type "error" :error {:type "overloaded_error" :message message}}}]
    (doseq [[protocol event] (conj (vec errors) [:openai-responses {:type "error" :message message}])]
      (testing protocol
        (with-provider protocol [(sse event)]
          (fn [connection _]
            (is (thrown-with-msg? Exception #"stream error: Overloaded for \[redacted\]$"
                                  (complete connection prompt)))))))))

(deftest a-silent-or-interrupted-turn-releases-the-caller
  (let [stalled (fn [exchange]
                  (start! exchange 200 0 {})
                  (write! exchange (frame (first (:openai-chat text-turn))))
                  (Thread/sleep 60000))]
    (with-redefs [provider/silence-limit-ms 300]
      (with-provider :openai-chat [stalled]
        (fn [connection _]
          (is (thrown-with-msg? Exception #"stopped responding" (complete connection prompt))))))
    (with-provider :openai-chat [stalled]
      (fn [connection _]
        (let [started (promise)
              error (promise)
              caller (Thread. #(deliver error (error-of (fn [] (complete connection prompt :emit (fn [_] (deliver started true)))))))]
          (.start caller)
          (is (true? (deref started 5000 false)))
          (.interrupt caller)
          (is (instance? InterruptedException (deref error 5000 nil))))))))

(deftest only-the-wait-for-the-provider-counts-as-silence
  (let [[before after] (split-at 1 (:openai-chat text-turn))
        pause (delay (Thread/sleep 900))
        thinking (fn [exchange]
                   (start! exchange 200 0 {})
                   (write! exchange (apply str (map frame before)))
                   (dotimes [_ 10] (Thread/sleep 100) (write! exchange ": keep-alive\n\n"))
                   (write! exchange (apply str (map frame after))))]
    (with-redefs [provider/silence-limit-ms 800]
      (with-provider :openai-chat [thinking (apply sse (:openai-chat text-turn))]
        (fn [connection _]
          (testing "a provider that still sends comments"
            (is (= "It is 3." (:content (complete connection prompt)))))
          (testing "a caller that is slow to show the text"
            (is (= "It is 3." (:content (complete connection prompt :emit (fn [_] @pause)))))))))))

(deftest an-answer-that-brings-only-signs-of-life-does-not-hold-the-turn-forever
  (doseq [[protocol sign] {:openai-chat ": keep-alive\n\n"
                           :openai-responses "data: {\"type\":\"keepalive\"}\n\n"
                           :anthropic-messages "event: ping\ndata: {\"type\":\"ping\"}\n\n"}]
    (testing protocol
      (let [alive (fn [exchange]
                    (start! exchange 200 0 {})
                    (try (dotimes [_ 200] (write! exchange sign) (Thread/sleep 50))
                         (catch IOException _)))]
        (with-redefs [provider/ping-limit-ms 500]
          (with-provider protocol [alive]
            (fn [connection _]
              (is (thrown-with-msg? Exception #"stopped responding" (complete connection prompt)))))
          (testing "the request is sent again"
            (with-provider protocol [alive (apply sse (text-turn protocol))]
              (fn [connection _]
                (is (= "It is 3." (:content (complete (assoc connection :retry-waits [0]) prompt))))))))))))

(deftest an-interrupted-turn-does-not-show-text-that-already-arrived
  (doseq [protocol protocols]
    (testing protocol
      (with-provider protocol [(apply sse (text-turn protocol))]
        (fn [connection _]
          (let [shown (atom [])
                error (error-of #(complete connection prompt
                                           :emit (fn [text]
                                                   (swap! shown conj text)
                                                   (.interrupt (Thread/currentThread)))))]
            (is (instance? InterruptedException error))
            (is (false? (Thread/interrupted)))
            (is (= ["It is "] @shown))))))))

(deftest a-turn-that-is-over-closes-a-body-that-does-not-end
  (doseq [[end events emit] [["finished" (:openai-chat text-turn) identity]
                             ["silent" (take 1 (:openai-chat text-turn)) identity]
                             ["interrupted" (:openai-chat text-turn) (fn [_] (.interrupt (Thread/currentThread)))]
                             ["failed" (:openai-chat text-turn) (fn [_] (throw (ex-info "Not shown." {})))]]]
    (testing end
      (let [over (promise)
            closed (promise)
            endless (fn [exchange]
                      (start! exchange 200 0 {})
                      (write! exchange (apply str (map frame events)))
                      (deref over 5000 nil)
                      (try (dotimes [_ 100] (write! exchange ": keep-alive\n\n") (Thread/sleep 50))
                           (deliver closed false)
                           (catch IOException _ (deliver closed true))))]
        (with-redefs [provider/silence-limit-ms 1000]
          (with-provider :openai-chat [endless]
            (fn [connection _]
              (is (= (not= end "finished") (some? (error-of #(complete connection prompt :emit emit)))))
              (deliver over true)
              (is (true? (deref closed 6000 nil))))))))))

(deftest event-framing-follows-the-stream-format-and-not-one-line-per-event
  (with-provider :openai-chat
    [(respond 200 {} (str ": keep-alive\r\n\r\nevent: chunk\r\nid: 1\r\n"
                          "data:{\"choices\":[{\"delta\":\r\ndata: {\"content\":\"é ✓\"},\r\n"
                          "data: \"finish_reason\":\"stop\"}]}\r\n\r\n"))]
    (fn [connection _]
      (is (= "é ✓" (:content (complete connection prompt)))))))
