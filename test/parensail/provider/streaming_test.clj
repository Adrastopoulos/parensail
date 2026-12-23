(ns parensail.provider.streaming-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider :as provider]
            [parensail.provider.http :refer [api-key complete error-of frame respond sse
                                             start! with-provider write!]]
            [parensail.provider.turns :refer [prompt protocols text-turn tool-turn]]))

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

(deftest event-framing-follows-the-stream-format-and-not-one-line-per-event
  (with-provider :openai-chat
    [(respond 200 {} (str ": keep-alive\r\n\r\nevent: chunk\r\nid: 1\r\n"
                          "data:{\"choices\":[{\"delta\":\r\ndata: {\"content\":\"é ✓\"},\r\n"
                          "data: \"finish_reason\":\"stop\"}]}\r\n\r\n"))]
    (fn [connection _]
      (is (= "é ✓" (:content (complete connection prompt)))))))
