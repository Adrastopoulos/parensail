(ns parensail.provider.usage-test
  (:require [clojure.test :refer [deftest is testing]]
            [parensail.provider :as provider]
            [parensail.provider.anthropic-messages :as messages]
            [parensail.provider.openai-chat :as chat]
            [parensail.provider.openai-responses :as responses]
            [parensail.provider.prices :as prices]
            [parensail.provider.turns :as turns]))

(defn- observed [protocol events]
  ;; Enter after SSE parsing; no HTTP client or listener. The real decoder
  ;; controls which events are consumed, including the terminal snapshot.
  (let [adapter (case protocol
                  :openai-chat chat/adapter
                  :openai-responses responses/adapter
                  :anthropic-messages messages/adapter)
        seen (atom [])
        stream (#'provider/measured-events protocol (remove #{"[DONE]"} events)
                                           #(swap! seen conj %))]
    ((:decode adapter) stream (constantly nil))
    @seen))

(deftest openai-input-already-includes-cache-hits
  (let [usage {:prompt_tokens 100 :completion_tokens 8
               :prompt_tokens_details {:cached_tokens 60}
               :completion_tokens_details {:reasoning_tokens 4}}
        chunk {:choices [] :usage usage}]
    (is (= [{:type :usage :input 100 :output 8 :cache-read 60}]
           (observed :openai-chat (concat (butlast (:openai-chat turns/text-turn)) [chunk chunk])))))
  (let [turn (:openai-responses turns/text-turn)
        usage {:input_tokens 120 :output_tokens 14
               :input_tokens_details {:cached_tokens 90 :cache_write_tokens 15}
               :output_tokens_details {:reasoning_tokens 10}}]
    (is (= [{:type :usage :input 120 :output 14 :cache-read 90 :cache-write 15}]
           (observed :openai-responses (assoc-in turn [3 :response :usage] usage))))))

(deftest messages-accounts-for-cache-once-and-replaces-cumulative-output
  (let [start {:type "message_start"
               :message {:usage {:input_tokens 5 :cache_read_input_tokens 70
                                 :cache_creation_input_tokens 25 :output_tokens 1}}}
        delta (fn [usage] {:type "message_delta" :usage usage})]
    (is (= [{:type :usage :input 100 :cache-read 70 :cache-write 25 :output 1}
            {:type :usage :input 100 :cache-read 70 :cache-write 25 :output 6}
            {:type :usage :input 100 :cache-read 70 :cache-write 25 :output 9}]
           (observed :anthropic-messages
                     [start (delta {:output_tokens 6}) (delta {:output_tokens 6})
                      (delta {:input_tokens 5 :output_tokens 9}) {:type "message_stop"}])))))

(deftest late-cache-counts-update-only-the-current-request
  (let [start {:type "message_start" :message {:usage {:input_tokens 8}}}
        delta {:type "message_delta" :usage {:cache_creation_input_tokens 12}}]
    (is (= [{:type :usage :input 8}
            {:type :usage :input 20 :cache-write 12}]
           (observed :anthropic-messages [start delta delta])))
    (is (= [{:type :usage :input 8}] (observed :anthropic-messages [start])))))

(deftest partial-and-invalid-reports
  (is (= [{:type :usage :cache-read 4}
          {:type :usage :cache-read 4 :input 7}
          {:type :usage :cache-read 4 :input 7 :output 0}]
         (observed :anthropic-messages
                   [{:type "message_start" :message {:usage {:cache_read_input_tokens 4}}}
                    {:type "message_delta" :usage {:input_tokens 3 :cache_creation_input_tokens -1}}
                    {:type "message_delta" :usage {:input_tokens nil :output_tokens 0}}])))
  (is (= [{:type :usage :output 2 :cache-read 0}]
         (observed :openai-chat
                   [{:usage "invalid"} {:usage {:total_tokens 100}}
                    {:usage {:prompt_tokens -1 :completion_tokens 1.5
                             :prompt_tokens_details {:cached_tokens "5"}}}
                    {:usage {:prompt_tokens true :completion_tokens 2
                             :prompt_tokens_details {:cached_tokens 0}}}])))
  (doseq [protocol turns/protocols]
    (testing (name protocol)
      (is (empty? (observed protocol (turns/text-turn protocol)))))))

(deftest private-tool-streams-expose-only-phase-and-reported-counts
  (let [status {:type :status :text "Preparing cell"}]
    (is (= [status] (observed :openai-chat (:openai-chat turns/tool-turn))))
    (is (= [] (observed :openai-responses (:openai-responses turns/tool-turn))))
    (is (= [status {:type :usage :output 9}]
           (observed :anthropic-messages (:anthropic-messages turns/tool-turn))))))

(deftest a-request-costs-what-the-price-page-says
  (doseq [[model usage micros] [["claude-opus-5-6" {:input 1000000 :cache-read 900000 :cache-write 100000 :output 1000} 700000]
                                ["claude-opus-5-6" {:input 100000 :cache-write 100000 :cache-write-long 100000} 800000]
                                ["gpt-6.3-astra" {:input 100000 :cache-read 50000 :output 1000} 460000]
                                ["gpt-6.3-astra" {:input 300000 :cache-read 300000 :output 1000} 300000]
                                ["unknown" {:input 5} nil] ["claude-opus-5-6" {:output 5} nil]]]
    (is (= micros (prices/cost model usage)) (pr-str model usage))))

(deftest only-a-chat-that-waits-long-pays-for-an-hour-in-the-cache
  (let [body (:body messages/adapter)]
    (is (= {:type "ephemeral" :ttl "1h"} (:cache_control (body {:model "m" :long-cache? true} []))))
    (is (= {:type "ephemeral"} (:cache_control (body {:model "m"} []))))))
