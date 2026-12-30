(ns parensail.agent.loop-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.loop :as agent]
            [parensail.provider :as provider]
            [parensail.session.core :as session]
            [support.http :as http]
            [support.turns :as turns])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest the-model-knows-the-home-of-the-person-which-the-sandbox-hides
  (let [ask {:index 0 :id "a" :function {:name "repl" :arguments (json/write-str {:code "(println (System/getProperty \"user.home\"))"})}}
        real (pr-str (System/getProperty "user.home"))]
    (http/with-provider :openai-chat [(http/sse {:choices [{:delta {:tool_calls [ask]} :finish_reason "tool_calls"}]} "[DONE]")
                                      (apply http/sse (:openai-chat turns/text-turn)) (apply http/sse (:openai-chat turns/text-turn))]
      (fn [connection requests]
        (doseq [commands [true false]]
          (let [s (session/open-session {:connection connection :workspace "." :model "m" :commands commands :interactive? true :event! identity})]
            (try (session/prompt! s "Where am I?") (finally ((:close! s))))))
        (let [system #(:content (first (get-in @requests [% :body :messages])))]
          (is (str/includes? (system 0) (str "Home of the user: " real)))
          (is (not= (System/getProperty "user.home") (first (str/split-lines (:content (peek (get-in @requests [1 :body :messages]))))))
              "The sandbox has another one.")
          (is (not (str/includes? (system 2) "Home of the user")) "Without a way out of the sandbox it is of no use."))))))

(deftest what-every-request-starts-with-stays-below-3000-tokens
  (let [root (.toFile (Files/createTempDirectory "size" (make-array FileAttribute 0)))]
    (try
      (http/with-provider :openai-chat [(apply http/sse (:openai-chat turns/text-turn))]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace (doto (io/file root "work") .mkdir) :model "m"
                                         :guidance-dir (io/file root "none") :state-dir (io/file root "state") :interactive? true :event! identity
                                         :commands true :agents true :background? true
                                         :web {:search {:server :engine :tool "find"}} :mcp {:engine {:command "/unavailable"}}})]
            (try (session/prompt! s "Hello") (finally ((:close! s))))
            (let [{:keys [messages tools]} (:body (first @requests))
                  size (+ (count (:content (first messages))) (count (json/write-str tools :escape-slash false)))]
              ;; A token of such text has about four characters. Three leave room for other models.
              (is (< size (* 3 3000)) (str size " characters"))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest the-commit-that-the-model-is-told-works-in-the-sandbox
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "commit" (make-array FileAttribute 0))))
        repo (doto (io/file root "repo") .mkdir)
        git! (fn [& args] (:out (apply shell/sh "git" (concat args [:dir (str repo)]))))]
    (try
      (git! "init" "-q")
      (git! "config" "user.name" "Test")
      (git! "config" "user.email" "test@example.org")
      (git! "config" "commit.gpgsign" "false")
      (http/with-provider :openai-chat [(apply http/sse (:openai-chat turns/text-turn))]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace repo :guidance-dir (io/file root "none") :model "m" :interactive? true :event! identity})]
            (try
              (session/prompt! s "Hello")
              (let [told (re-find #"\(sh \"git\" \"commit\"[^)]*\)" (:content (first (get-in @requests [0 :body :messages]))))]
                (session/evaluate! s "(do (spit \"a\" \"x\") (sh \"git\" \"add\" \"a\"))")
                (session/evaluate! s told)
                (is (= "Title\n\nReason" (str/trim (git! "log" "-1" "--format=%B")))))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest the-model-knows-whether-a-test-in-the-sandbox-can-open-a-port
  (http/with-provider :openai-chat [(apply http/sse (:openai-chat turns/text-turn))]
    (fn [connection requests]
      (let [s (session/open-session {:connection connection :workspace "." :model "m" :interactive? true :event! identity})]
        (try
          (session/prompt! s "Hello")
          (let [opened (session/evaluate! s "(try (.close (java.net.ServerSocket. 0 1 (java.net.InetAddress/getLoopbackAddress))) :open (catch java.net.SocketException e (ex-message e)))")
                system (:content (first (get-in @requests [0 :body :messages])))]
            (is (= (not= ":open" opened) (str/includes? system "fails with \"Operation not permitted\"")) opened))
          (finally ((:close! s))))))))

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
                     (mapv #(first (str/split (:content %) #"\n" 2)) (rest messages))))
              (is (str/includes? (:content (peek messages)) "previous task was interrupted"))
              (is (= "call_1" (get-in messages [4 :tool_calls 0 :id])
                     (get-in messages [5 :tool_call_id])))
              (is (= "Append once." (get-in messages [4 :reasoning_content])))))))
      (finally (io/delete-file log true) (io/delete-file root)))))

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

(deftest a-bounded-agent-hands-in-what-it-has-instead-of-losing-it
  (let [call (fn [id] {:role "assistant" :content "Two of three files checked."
                       :tool_calls [{:id id :type "function" :function {:name "repl" :arguments "{\"code\":\"1\"}"}}]})
        ran (atom 0)
        run (fn [last-reply]
              (let [replies (atom [(call "a") (call "b") last-reply])
                    sent (atom [])
                    session {:turn-limit 2 :evaluate (fn [& _] (swap! ran inc) "1")
                             :complete (fn [_ messages] (swap! sent conj messages) (ffirst (swap-vals! replies rest)))}]
                [(agent/turn session [] "Check the files") @sent]))
        [messages sent] (run {:role "assistant" :content "Two are fine, one is open."})]
    (is (= "Two are fine, one is open." (:content (peek messages))))
    (is (re-find #"all 2 requests" (:content (peek (peek sent)))))
    (is (= 2 @ran))
    ;; A model that calls a tool anyway does not run it, and leaves no call without a result.
    (let [[messages] (run (call "c"))]
      (is (= {:role "assistant" :content "Two of three files checked."} (peek messages)))
      (is (= 4 @ran)))))

(deftest a-turn-can-end-after-a-round-to-wait-for-an-answer
  (let [asked (atom false)
        messages (agent/turn {:stop? (fn [] @asked) :evaluate (fn [& _] (reset! asked true) "Asked.")
                              :complete (fn [& _] {:role "assistant" :content ""
                                                   :tool_calls [{:id "a" :type "function" :function {:name "repl" :arguments "{\"code\":\"1\"}"}}]})}
                             [] "Decide")]
    (is (= ["user" "assistant" "tool"] (map :role messages)))))
