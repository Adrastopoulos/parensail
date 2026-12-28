(ns parensail.provider.images-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider.http :refer [complete error-of respond sse with-provider]]
            [parensail.provider.turns :refer [code protocols text-turn]]))

(def ^:private red {:media-type "image/png" :data "cmVk"})
(def ^:private blue {:media-type "image/jpeg" :data "Ymx1ZQ=="})
(def ^:private red-url "data:image/png;base64,cmVk")
(def ^:private blue-url "data:image/jpeg;base64,Ymx1ZQ==")

(defn- call [id] {:id id :type "function" :function {:name "repl" :arguments code}})

(def ^:private conversation
  [{:role "system" :content "Be brief."}
   {:role "user" :content "[Image 1] What is this?" :images [red]}
   {:role "assistant" :content "" :tool_calls [(call "a") (call "b") (call "c")]}
   {:role "tool" :tool_call_id "a" :content "first" :images [red blue]}
   {:role "tool" :tool_call_id "b" :content "second"}
   {:role "tool" :tool_call_id "c" :content "third" :images [blue]}
   {:role "user" :content "Go on."}])

(def ^:private expected
  {:openai-chat
   [{:role "system" :content "Be brief."}
    {:role "user" :content [{:type "text" :text "[Image 1] What is this?"} {:type "image_url" :image_url {:url red-url}}]}
    {:role "assistant" :content "" :tool_calls [(call "a") (call "b") (call "c")]}
    {:role "tool" :tool_call_id "a" :content "first"}
    {:role "tool" :tool_call_id "b" :content "second"}
    {:role "tool" :tool_call_id "c" :content "third"}
    {:role "user" :content [{:type "text" :text "Images from tool call a:"}
                            {:type "image_url" :image_url {:url red-url}} {:type "image_url" :image_url {:url blue-url}}]}
    {:role "user" :content [{:type "text" :text "Images from tool call c:"} {:type "image_url" :image_url {:url blue-url}}]}
    {:role "user" :content "Go on."}]
   :openai-responses
   [{:role "system" :content "Be brief."}
    {:role "user" :content [{:type "input_text" :text "[Image 1] What is this?"} {:type "input_image" :image_url red-url}]}
    {:type "function_call" :call_id "a" :name "repl" :arguments code}
    {:type "function_call" :call_id "b" :name "repl" :arguments code}
    {:type "function_call" :call_id "c" :name "repl" :arguments code}
    {:type "function_call_output" :call_id "a"
     :output [{:type "input_text" :text "first"} {:type "input_image" :image_url red-url} {:type "input_image" :image_url blue-url}]}
    {:type "function_call_output" :call_id "b" :output "second"}
    {:type "function_call_output" :call_id "c" :output [{:type "input_text" :text "third"} {:type "input_image" :image_url blue-url}]}
    {:role "user" :content "Go on."}]
   :anthropic-messages
   (let [image (fn [{:keys [media-type data]}] {:type "image" :source {:type "base64" :media_type media-type :data data}})
         use (fn [id] {:type "tool_use" :id id :name "repl" :input {:code "(+ 1 2)"}})]
     [{:role "user" :content [{:type "text" :text "[Image 1] What is this?"} (image red)]}
      {:role "assistant" :content [(use "a") (use "b") (use "c")]}
      {:role "user" :content [{:type "tool_result" :tool_use_id "a" :content [{:type "text" :text "first"} (image red) (image blue)]}
                              {:type "tool_result" :tool_use_id "b" :content "second"}
                              {:type "tool_result" :tool_use_id "c" :content [{:type "text" :text "third"} (image blue)]}
                              {:type "text" :text "Go on."}]}])})

(deftest each-protocol-receives-the-images-of-prompts-and-tool-results
  (doseq [protocol protocols]
    (testing protocol
      (with-provider protocol [(apply sse (text-turn protocol))]
        (fn [connection requests]
          (complete connection conversation)
          (let [{:keys [messages input]} (:body (first @requests))]
            (is (= (expected protocol) (or messages input)))))))))

(deftest an-endpoint-without-image-support-is-asked-once-and-its-error-is-shown
  (doseq [protocol protocols]
    (testing protocol
      (with-provider protocol [(respond 400 {} "{\"error\":{\"message\":\"This model does not support image input.\"}}")
                               (apply sse (text-turn protocol))]
        (fn [connection requests]
          (let [error (error-of #(complete connection conversation))]
            (is (str/includes? (ex-message error) "HTTP 400: This model does not support image input."))
            (is (= 1 (count @requests)))))))))
