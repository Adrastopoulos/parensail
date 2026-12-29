(ns parensail.agent.loop-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.agent.loop :as agent]
            [parensail.provider :as provider]
            [parensail.session.core :as session]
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
          (let [s (session/open-session {:connection connection :workspace root :model "model-a"
                                         :interactive? true :event! identity :approve (constantly false)})]
            (try
              (session/prompt! s "first")
              (is (thrown-with-msg? Exception #"HTTP 429" (session/prompt! s "discard")))
              (is (thrown-with-msg? Exception #"HTTP 429" (session/prompt! s "append")))
              (session/prompt! s "continue")
              (finally ((:close! s))))
            (is (= 5 (count @requests)))
            (is (= "x" (slurp log)))
            (let [messages (get-in (last @requests) [:body :messages])]
              (is (= ["first" "It is 3." "append" "" "1" "continue"]
                     (mapv :content (rest messages))))
              (is (= "call_1" (get-in messages [4 :tool_calls 0 :id])
                     (get-in messages [5 :tool_call_id])))
              (is (= "Append once." (get-in messages [4 :reasoning_content])))))))
      (finally (io/delete-file log true) (io/delete-file root)))))

(deftest provider-native-parts-only-follow-the-unchanged-projected-prefix
  (let [call (fn [id]
               (http/sse {:choices [{:delta {:reasoning_content (str "private-" id)
                                             :tool_calls [{:index 0 :id id :type "function"
                                                           :function {:name "repl" :arguments "{\"code\":\"1\"}"}}]}
                                     :finish_reason "tool_calls"}]} "[DONE]"))
        reply (apply http/sse (:openai-chat turns/text-turn))]
    (http/with-provider :openai-chat [(call "a") (call "b") (call "c") (call "d") reply]
      (fn [connection requests]
        (let [session {:complete (provider/completer {:connection connection :model "model-a" :emit identity})
                       :tool-history-chars 32 :evaluate (fn [_ _] "1")}
              completed (agent/turn session [{:role "system" :content "Keep it short."}] "Investigate.")
              sent #(get-in @requests [% :body :messages])
              ids #(mapv :tool_call_id (filter :tool_call_id %))]
          (is (= ["a" "b" "c" "d"] (ids completed)))
          (is (= ["a" "b"] (ids (sent 2))))
          (is (= ["c"] (ids (sent 3))))
          (is (empty? (keep :reasoning_content (sent 3))))
          (is (= ["c" "d"] (ids (sent 4))))
          (is (= (sent 3) (subvec (sent 4) 0 (count (sent 3)))))
          (is (= ["private-d"] (keep :reasoning_content (sent 4)))))))))

(deftest one-shot-prompts-and-reviews-propagate-provider-errors
  (let [failure (http/respond 503 {} "")]
    (http/with-provider :openai-chat [failure failure]
      (fn [connection _]
        (let [session {:connection connection :model "model-a" :emit identity}]
          (let [s (session/open-session (assoc session :workspace "." :event! identity))]
            (try (is (thrown-with-msg? clojure.lang.ExceptionInfo #"HTTP 503" ((:prompt! s) "once")))
                 (finally ((:close! s)))))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"HTTP 503"
                                (agent/turn {:complete (provider/completer session)} [] "review"))))))))
