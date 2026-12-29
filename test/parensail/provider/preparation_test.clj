(ns parensail.provider.preparation-test
  (:require [clojure.test :refer [deftest is testing]]
            [parensail.provider.http :refer [complete error-of sse with-provider]]
            [parensail.provider.turns :refer [prompt protocols]]))

(def ^:private preparing {:type :status :text "Writing code"})

(defn- call
  "The events that start a call and stream its arguments, but do not finish it."
  [protocol index tool fragments]
  (case protocol
    :openai-chat
    (cons {:choices [{:delta {:tool_calls [{:index index :id (str "call_" index) :function {:name tool :arguments ""}}]}}]}
          (for [text fragments]
            {:choices [{:delta {:tool_calls [{:index index :function {:arguments text}}]}}]}))
    :openai-responses
    (cons {:type "response.output_item.added" :output_index index
           :item {:type "function_call" :call_id (str "call_" index) :name tool :arguments ""}}
          (for [text fragments]
            {:type "response.function_call_arguments.delta" :output_index index :delta text}))
    :anthropic-messages
    (cons {:type "content_block_start" :index index
           :content_block {:type "tool_use" :id (str "call_" index) :name tool :input {}}}
          (for [text fragments]
            {:type "content_block_delta" :index index :delta {:type "input_json_delta" :partial_json text}}))))

(defn- observed [protocol events]
  (let [seen (atom [])]
    (with-provider protocol [(apply sse events)]
      (fn [connection _]
        ;; No call here is complete, so none may reach the caller.
        (is (some? (error-of #(complete connection prompt :observe (fn [event] (swap! seen conj event))))))))
    @seen))

(deftest the-title-of-a-call-is-shown-once-while-its-code-is-still-written
  (doseq [protocol protocols
          fragments [["{\"title\": \"Run \\\"π\\\" tests\"" ", \"code\": \"(run"]
                     ["{\"ti" "tle\":\"Run \\" "\"\\u03" "c0\\\" te" "sts" "\",\"code\":\"" "(run" " \\\"a\\\")"]]]
    (testing [protocol fragments]
      (is (= [preparing (assoc preparing :title "Run \"π\" tests")]
             (observed protocol (concat (call protocol 0 "repl" fragments)
                                        (call protocol 1 "repl" ["{\"title\":\"Next\",\"code\":\""]))))))))

(deftest interleaved-calls-do-not-mix-their-titles
  (let [[start & fragments] (call :openai-chat 0 "repl" ["{\"title\":\"Run " "tests\",\"code\":\""])
        [other & others] (call :openai-chat 1 "repl" ["{\"title\":\"Read " "files\",\"code\":\""])]
    (is (= [preparing (assoc preparing :title "Run tests")]
           (observed :openai-chat (list* start other (interleave others fragments)))))))

(deftest only-a-plain-title-of-an-unfinished-cell-leaves-the-arguments
  (doseq [protocol protocols
          [reason tool arguments]
          [["code first" "repl" "{\"code\":\"(slurp \\\"private\\\")\",\"title\":\"Read\","]
           ["unfinished title" "repl" "{\"title\":\"Read priv"]
           ["unfinished escape" "repl" "{\"title\":\"Read\\\""]
           ["nested title" "repl" "{\"input\":{\"title\":\"Read\","]
           ["no text" "repl" "{\"title\":\" \",\"code\":\""]
           ["not text" "repl" "{\"title\":{\"a\":1},\"code\":\""]
           ["terminal control" "repl" "{\"title\":\"\\u001b[2JRead\",\"code\":\""]
           ["invalid escape" "repl" "{\"title\":\"\\x41\",\"code\":\""]
           ["long title" "repl" (str "{\"title\":\"" (apply str (repeat 121 "a")) "\",\"code\":\"")]
           ["unknown tool" "shell" "{\"title\":\"Read\",\"code\":\""]
           ["finished cell" "repl" "{\"title\":\"Read\",\"code\":\"1\"}"]]]
    (testing [protocol reason]
      (is (= [preparing] (observed protocol (call protocol 0 tool [arguments])))))))

(deftest the-lines-of-code-are-counted-while-it-is-written-and-its-text-stays-private
  (doseq [protocol protocols]
    (testing protocol
      ;; A line end is \\n in the arguments. \\\\n is a backslash and an n in the code.
      (is (= [preparing (assoc preparing :title "Run") {:type :writing :lines 2}]
             (observed protocol (call protocol 0 "repl" ["{\"title\":\"Run\",\"code\":\"(a \\\\n)\\" "n(b)\\n(c)"])))))))
