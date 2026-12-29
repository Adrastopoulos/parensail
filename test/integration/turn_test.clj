(ns integration.turn-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]
            [parensail.image :as image]
            [support.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tool [index code]
  {:index index :id (str "op" index) :function {:name "repl" :arguments (json/write-str {:code code})}})

(defn- response [& calls]
  (http/sse {:choices [(if (seq calls)
                         {:delta {:tool_calls calls} :finish_reason "tool_calls"}
                         {:delta {:content "finished"} :finish_reason "stop"})]} "[DONE]"))

(defn- run-task [responders settings f]
  (let [root (.toFile (Files/createTempDirectory "turn" (make-array FileAttribute 0)))
        ws (io/file root "checkout")]
    (.mkdir ws)
    (try
      (http/with-provider :openai-chat responders
        (fn [conn requests]
          (let [s (session/open-session (merge {:workspace ws :connection conn :model "model"
                                                :state-dir (io/file root "state") :save? true
                                                :interactive? true :event! identity} settings))]
            (try (f s ws requests) (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- compute [code]
  (assoc-in (tool 0 code) [:function :arguments] (json/write-str {:title "Check calculation" :code code :final true})))

(deftest a-checked-calculation-answers-once-without-a-second-request-and-resumes-as-an-answer
  (let [live (image/open {:no-history true})
        deltas (atom [])
        first-reply (response (compute "(let [a (+ 500 76)] (assert (> a 500)) (str a \"\\nλ\"))"))]
    (try
      (run-task [first-reply (response)] {:image live :event! #(when (= :delta (:type %)) (swap! deltas conj (:text %)))}
                (fn [s _ requests]
                  (session/prompt! s "Sum 500 and 76")
                  (is (= 1 (count @requests)))
                  (is (= ["576\nλ"] @deltas))
                  ((:close! s))
                  (let [next-session (session/open-session (assoc (:settings s) :resume (:id s)))]
                    (try
                      (session/prompt! next-session "Continue")
                      (let [sent (get-in (last @requests) [:body :messages])]
                        (is (= ["assistant" "tool" "assistant" "user"] (mapv :role (take-last 4 sent))))
                        (is (= "576\nλ" (:content (last (butlast sent))))))
                      (finally ((:close! next-session)))))))
      (finally (image/close! live)))))

(deftest exceptions-mixed-output-and-multiple-calls-still-return-to-the-model
  (run-task [(response (compute "(assert false) \"wrong\""))
             (response (compute "(println \"progress\") \"ambiguous\""))
             (response (compute "1001"))
             (response (compute "(.repeat \"x\" 40000)"))
             (response (compute "\"first\"") (tool 1 "\"second\""))
             (response)] {}
            (fn [s _ requests]
              (session/prompt! s "Compute")
              (is (= 6 (count @requests)))
              (is (= "finished" (:content (peek (:messages @(:state s)))))))))

(deftest a-correction-beats-a-computed-answer
  (let [steer (atom nil)]
    (run-task [(response (compute "(str 123)")) (response)]
              {:steer! #(first (reset-vals! steer nil))
               :event! #(when (= :result (:type %)) (reset! steer "Use another unit"))}
              (fn [s _ requests]
                (session/prompt! s "Compute")
                (is (= "Use another unit" (:content (peek (get-in @requests [1 :body :messages])))))
                (is (= "finished" (:content (peek (:messages @(:state s))))))))))

(deftest a-final-flag-never-authorizes-a-host-command
  (run-task [(response (compute "(host/run \"touch denied\") \"done\"")) (response)]
            {:commands true :approve (constantly false)}
            (fn [s ws requests]
              (session/prompt! s "Compute")
              (is (= 2 (count @requests)) "A cell with a refusal is no answer.")
              (is (not (.exists (io/file ws "denied")))))))

(deftest a-refusal-ends-only-its-own-cell-and-nobody-is-asked-the-same-again
  (let [asked (atom [])
        reading (fn [i code] (assoc-in (tool i code) [:function :arguments] (json/write-str {:title "Look" :code code :reads true})))
        denied "(do (println \"before\") (host/run \"touch denied\"))"]
    (run-task [(response (reading 0 denied) (reading 1 "(+ 40 2)") (reading 2 "(do (Thread/sleep 300) (+ 50 2))"))
               (response (tool 0 denied))
               (response)
               (response (tool 0 denied))
               (response)]
              {:commands true :approve (fn [action] (swap! asked conj action) false)}
              (fn [s ws requests]
                (session/prompt! s "Look")
                (let [[a b c] (map :content (take-last 3 (get-in @requests [1 :body :messages])))]
                  (is (str/starts-with? a "before\n"))
                  (is (str/includes? a "The user does not want this."))
                  (is (= ["42" "52"] [b c])))
                (is (str/includes? (:content (peek (get-in @requests [2 :body :messages]))) "The user does not want this."))
                (is (= 1 (count @asked)))
                (session/prompt! s "Try again")
                (is (= 2 (count @asked)) "A new turn may ask again.")
                (is (not (.exists (io/file ws "denied"))))))))

(deftest tool-and-usage-events-never-publish-private-provider-reasoning
  (let [events (atom [])
        call (assoc-in (tool 0 "(+ 2 3)") [:function :arguments]
                       (json/write-str {:title "Compute the sum" :code "(+ 2 3)"}))
        first-turn (http/sse {:choices [{:delta {:reasoning_content "not public"}}]}
                             {:choices [{:delta {:tool_calls [call]} :finish_reason "tool_calls"}]}
                             "[DONE]")
        done (http/sse {:choices [{:delta {:content "hello"} :finish_reason "stop"}]}
                       {:choices [] :usage {:prompt_tokens 54 :completion_tokens 6}} "[DONE]")]
    (run-task [first-turn done] {:event! #(swap! events conj %)}
              (fn [s _ _]
                (session/prompt! s "check 2 + 3")
                (is (= {:input 54 :output 6} (:usage @(:state s))))
                (is (= ["Compute the sum"] (vec (keep :title @events))))
                (is (not (str/includes? (pr-str @events) "not public")))
                (is (= ["hello"] (map :text (filter #(= :delta (:type %)) @events))))))))

(deftest normal-work-continues-past-32-real-provider-rounds
  (let [calls (for [n (range 40)]
                (response (tool 0 (str "(spit \"log\" \"" n "\\n\" :append true)"))))]
    (run-task (concat calls [(response)]) {}
              (fn [s ws requests]
                (session/prompt! s "Write a sequence, once each.")
                (is (= (mapv str (range 40)) (str/split-lines (slurp (io/file ws "log")))))
                (is (= "finished" (:content (peek (:messages @(:state s))))))
                (is (false? (:interrupted? @(:state s))))
                (is (= "Write a sequence, once each." (get-in (last @requests) [:body :messages 1 :content])))))))

(deftest steering-between-cells-preserves-results-but-does-not-perform-a-superseded-write
  (let [steer (atom nil)
        events (fn [{:keys [type]}] (when (= :result type) (reset! steer "Don't write the second file.")))]
    (run-task [(response (tool 0 "(spit \"a\" \"once\")") (tool 1 "(spit \"b\" \"never\")")) (response)]
              {:steer! #(first (reset-vals! steer nil)) :event! events}
              (fn [s ws requests]
                (session/prompt! s "Write both files.")
                (is (= "once" (slurp (io/file ws "a"))))
                (is (not (.exists (io/file ws "b"))))
                (let [messages (get-in (last @requests) [:body :messages])]
                  (is (= ["op0" "op1"] (vec (keep :tool_call_id messages))))
                  (is (= "nil" (:content (nth messages 3))))
                  (is (= {:role "user" :content "Don't write the second file."} (last messages))))))))

(deftest cancellation-as-a-result-arrives-keeps-the-completed-write-and-stops-the-batch
  (doseq [another? [false true]]
    (let [write "(do (spit \"a\" \"written\" :append true) 42)"
          calls (cond-> [(tool 0 write)] another? (conj (tool 1 "(spit \"b\" \"never\")")))
          stop (fn [{:keys [type]}] (when (= type :result) (.interrupt (Thread/currentThread))))]
      (run-task [(apply response calls)] {:event! stop}
                (fn [s ws requests]
                  (try (is (thrown? InterruptedException (session/prompt! s "Write both.")))
                       (finally (Thread/interrupted)))
                  ((:close! s))
                  (is (= 1 (count @requests)))
                  (is (= "written" (slurp (io/file ws "a"))))
                  (is (not (.exists (io/file ws "b"))))
                  (with-open [store (history/open-session (:settings s) (:id s))]
                    (let [{:keys [messages interrupted?]} (:snapshot store)]
                      (is interrupted?)
                      (is (= (mapv :id calls) (vec (keep :tool_call_id messages))))
                      (is (= another? (boolean (:skipped? (peek messages)))))
                      (is (= [{:code write :result "42"}] (history/recent-cells messages))))))))))

(deftest a-refused-cell-is-not-replayed-after-a-mid-turn-checkpoint
  (run-task [(response (tool 0 "(spit \"file\" \"forbidden\")")) (response)]
            {:ask true :approve (constantly false)}
            (fn [s ws requests]
              (session/prompt! s "Make a file")
              (is (not (.exists (io/file ws "file"))))
              (is (nil? (:pending @(:state s))))
              (is (str/starts-with? (:content (peek (get-in @requests [1 :body :messages]))) "Cell declined.")))))

(deftest a-side-question-knows-the-running-turn-but-never-becomes-part-of-it
  (run-task [(response (tool 0 "(do (println \"fact\" 4711) (spit \"step\" \"x\"))"))
             (response (tool 0 "(while (not (.exists (io/file \"go\"))) (Thread/sleep 10))"))
             (response (tool 0 "(spit \"changed\" \"x\")"))
             (response)
             (response)] {:commands true :full true}
            (fn [s ws requests]
              (let [turn (future (session/prompt! s "Main work"))]
                (while (< (count @requests) 2) (Thread/sleep 10))
                (is (= "finished" (session/aside! s "On the side?")))
                (is (not (realized? turn)))
                (spit (io/file ws "go") "x")
                @turn
                (let [[_ _ side _ main] (map #(pr-str (get-in % [:body :messages])) @requests)]
                  (is (str/includes? side "Main work"))
                  (is (str/includes? side "fact 4711"))
                  (is (not (.exists (io/file ws "changed"))) "A side question can only read.")
                  (is (not (str/includes? main "On the side?")))
                  (is (not (str/includes? (pr-str (:messages @(:state s))) "On the side?"))))
                (is (thrown? clojure.lang.ExceptionInfo (session/aside! s "  ")))
                (is (= 5 (count @requests)))))))
