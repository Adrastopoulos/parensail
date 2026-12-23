(ns parensail.agent-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent :as agent]
            [parensail.main :as main]
            [parensail.provider.http :as http]
            [parensail.provider.turns :as turns])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest interactive-errors-keep-completed-tool-rounds-without-replaying-writes
  (let [root (.toFile (Files/createTempDirectory "recovery" (make-array FileAttribute 0)))
        log (io/file root "log")
        failure (http/respond 429 {} "{\"error\":{\"message\":\"busy\\u001b[31m\"}}")
        answer (apply http/sse (:openai-chat turns/text-turn))
        call {:index 0 :id "call_1" :function {:name "repl" :arguments (json/write-str
              {:code "(spit \"log\" \"x\" :append true) (count (slurp \"log\"))"})}}
        write (http/sse {:choices [{:delta {:reasoning_content "Append once." :tool_calls [call]}
                                    :finish_reason "tool_calls"}]} "[DONE]")]
    (try
      (http/with-provider :openai-chat [answer failure write failure answer]
        (fn [connection requests]
          (let [err (java.io.StringWriter.)]
            (binding [*err* err]
              (with-out-str
                (with-in-str "first\ndiscard\nappend\ncontinue\n/quit\n"
                  (#'main/run-session {:connection connection :workspace root :model "model-a" :yes true}))))
            (is (= 5 (count @requests)))
            (is (= 2 (count (re-seq #"HTTP 429" (str err)))))
            (is (not (str/includes? (str err) "\u001b")))
            (is (= "x" (slurp log)))
            (let [messages (get-in (last @requests) [:body :messages])]
              (is (= ["first" "It is 3." "append" "" "1" "continue"]
                     (mapv :content (rest messages))))
              (is (= "call_1" (get-in messages [4 :tool_calls 0 :id])
                     (get-in messages [5 :tool_call_id])))
              (is (= "Append once." (get-in messages [4 :reasoning_content])))))))
      (finally (io/delete-file log true) (io/delete-file root)))))

(deftest one-shot-prompts-and-reviews-propagate-provider-errors
  (let [failure (http/respond 503 {} "")]
    (http/with-provider :openai-chat [failure failure]
      (fn [connection _]
        (let [session {:connection connection :model "model-a" :emit identity}]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"HTTP 503"
                                (#'main/run-session (assoc session :prompt "once" :workspace "."))))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"HTTP 503"
                                (agent/turn session [] "review"))))))))
