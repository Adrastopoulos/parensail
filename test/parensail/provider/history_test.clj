(ns parensail.provider.history-test
  (:require [clojure.test :refer [deftest is testing]]
            [parensail.provider.http :refer [complete sse with-provider]]
            [parensail.provider.turns :refer [code prompt protocols text-turn tool-turn]]))

(def ^:private tool-message
  {:role "assistant" :content "Checking."
   :tool_calls [{:id "call_1" :type "function" :function {:name "repl" :arguments code}}]})

(def ^:private tool-result {:role "tool" :tool_call_id "call_1" :content "3"})

(def ^:private native-turn
  "How each protocol must receive its own tool turn, and the result, again."
  {:openai-chat
   [(-> tool-message
        (assoc :reasoning_content "Add them."
               :reasoning_details [{:type "reasoning.encrypted" :data "sealed"}])
        (assoc-in [:tool_calls 0 :extra_content] {:google {:thought_signature "sealed"}}))
    tool-result]
   :openai-responses
   (conj (into [] (keep :item) (:openai-responses tool-turn))
         {:type "function_call_output" :call_id "call_1" :output "3"})
   :anthropic-messages
   [{:role "assistant"
     :content [{:type "thinking" :thinking "" :signature "sealed"}
               {:type "redacted_thinking" :data "sealed"}
               {:type "text" :text "Checking."}
               {:type "tool_use" :id "call_1" :name "repl" :input {:code "(+ 1 2)"}}]}
    {:role "user" :content [{:type "tool_result" :tool_use_id "call_1" :content "3"}]}]})

(def ^:private portable-turn
  "How each protocol must receive that turn from another model or endpoint."
  {:openai-chat [tool-message tool-result]
   :openai-responses
   [{:role "assistant" :content "Checking."}
    {:type "function_call" :call_id "call_1" :name "repl" :arguments code}
    {:type "function_call_output" :call_id "call_1" :output "3"}]
   :anthropic-messages
   (update-in (:anthropic-messages native-turn) [0 :content] subvec 2)})

(defn- sent-turn [request]
  ;; Without the system and user messages, which precede the turn.
  (let [{:keys [messages input system]} (:body request)]
    (vec (drop (if system 1 2) (or messages input)))))

(defn- tool-history [protocol]
  (with-provider protocol [(apply sse (tool-turn protocol))]
    (fn [connection _] (conj prompt (complete connection prompt) tool-result))))

(deftest tool-loop-returns-the-result-with-the-reasoning-that-produced-the-call
  (doseq [protocol protocols]
    (testing protocol
      (with-provider protocol [(apply sse (tool-turn protocol)) (apply sse (text-turn protocol))]
        (fn [connection requests]
          (let [shown (atom [])
                call (complete connection prompt :emit #(swap! shown conj %))
                answer (complete connection (conj prompt call tool-result) :emit #(swap! shown conj %))]
            (is (= tool-message call))
            (is (= {:role "assistant" :content "It is 3."} answer))
            (is (= ["Checking." "It is " "3."] @shown))
            (is (= (native-turn protocol) (sent-turn (second @requests))))))))))

(deftest history-moves-to-another-protocol-without-private-reasoning
  (doseq [from protocols, to protocols :when (not= from to)]
    (testing [from to]
      (let [history (tool-history from)]
        (with-provider to [(apply sse (text-turn to))]
          (fn [connection requests]
            (complete connection history)
            (is (= (portable-turn to) (sent-turn (first @requests))))))))))

(deftest private-reasoning-goes-only-to-the-model-and-endpoint-that-made-it
  (doseq [protocol protocols]
    (testing protocol
      (with-provider protocol [(apply sse (tool-turn protocol)) (apply sse (text-turn protocol))]
        (fn [connection requests]
          (let [history (conj prompt (complete connection prompt) tool-result)]
            (complete connection history :model "model-b")
            (is (= (portable-turn protocol) (sent-turn (second @requests))))
            (with-provider protocol [(apply sse (text-turn protocol))]
              (fn [other requests]
                (complete other history)
                (is (= (portable-turn protocol) (sent-turn (first @requests))))))))))))

(deftest anthropic-accepts-calls-that-other-protocols-allow
  (let [call (fn [id arguments] {:id id :type "function" :function {:name "repl" :arguments arguments}})
        history (conj prompt
                      {:role "assistant" :content "\n" :tool_calls [(call "functions.repl:0" "{\"code\":")
                                                                    (call "functions.repl:1" code)]}
                      {:role "tool" :tool_call_id "functions.repl:0" :content "Invalid tool call."}
                      {:role "tool" :tool_call_id "functions.repl:1" :content "3"}
                      {:role "user" :content "Go on."})]
    (with-provider :anthropic-messages [(apply sse (text-turn :anthropic-messages))]
      (fn [connection requests]
        (complete connection history)
        (is (= [{:role "user" :content [{:type "text" :text "Add 1 and 2."}]}
                {:role "assistant"
                 :content [{:type "tool_use" :id "functions_repl_0" :name "repl" :input {:INVALID_JSON "{\"code\":"}}
                           {:type "tool_use" :id "functions_repl_1" :name "repl" :input {:code "(+ 1 2)"}}]}
                {:role "user"
                 :content [{:type "tool_result" :tool_use_id "functions_repl_0" :content "Invalid tool call."}
                           {:type "tool_result" :tool_use_id "functions_repl_1" :content "3"}
                           {:type "text" :text "Go on."}]}]
               (get-in (first @requests) [:body :messages])))
        (is (= [{:type "text" :text "Be brief."}] (get-in (first @requests) [:body :system])))))))
