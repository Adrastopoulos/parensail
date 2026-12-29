(ns parensail.session.transcript-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]))

(defn- call [id code]
  {:id id :type "function" :function {:name "repl" :arguments (json/write-str {:code code})}})

(defn- assistant [& calls]
  {:role "assistant" :content "" :tool_calls (vec calls)})

(defn- result [id text]
  {:role "tool" :tool_call_id id :content text})

(deftest results-follow-transcript-order-and-stay-in-their-round
  (let [messages [(result "a" "orphan")
                  (assistant (call "a" "first") (call "b" "second")
                             (assoc-in (call "other" "ignored") [:function :name] "search")
                             (call "missing" "unfinished"))
                  (result "b" "B") (result "other" "unrelated") (result "a" "A")
                  (assistant (call "a" "third"))
                  (result "missing" "stale") (result "a" "C")
                  (assistant) (result "a" "late")
                  (assistant (call "d" "fourth")) {:role "user" :content "stop"}
                  (result "d" "too late")]]
    (is (= [{:code "second" :result "B"} {:code "first" :result "A"} {:code "third" :result "C"}]
           (history/recent-cells messages)))))

(deftest invalid-arguments-do-not-hide-valid-cells
  (doseq [args [nil 42 {} "{" "null" "[]" "{}" (json/write-str {:code 1})
                (json/write-str {:code "  \n"}) (str (json/write-str {:code "bad"}) " trailing")]]
    (let [bad (assoc-in (call "x" "ignored") [:function :arguments] args)]
      (is (= [{:code "ok" :result "nil"}]
             (history/recent-cells [(assistant bad (call "y" "ok"))
                                    (result "x" "invalid") (result "y" "nil")]))))))

(deftest only-display-text-is-recovered
  (let [code "  (throw (Exception. \"never run\"))\n"
        args (json/write-str {:code code :title "title"})
        message (with-meta (assistant (assoc-in (call "a" code) [:function :arguments] args))
                  {:wire "not displayed"})
        cells (history/recent-cells [message (with-meta (result "a" "Error: 🐛\n") {:wire "hidden"})])]
    (is (= [{:code code :result "Error: 🐛\n"}] cells))
    (is (nil? (meta (first cells))))))

(deftest incomplete-and-skipped-calls-are-not-results
  (is (= [] (history/recent-cells [])))
  (is (= [] (history/recent-cells
             [(assistant (call "a" "one") (call "b" "two") (call "c" "three"))
              (assoc (result "a" "Redirected") :skipped? true)
              (assoc (result "b" "Interrupted") :skipped? true)]))))

(deftest the-limit-counts-completed-cells-not-messages
  (let [messages (into [] (mapcat (fn [i] [(assistant (call "id" (str i)))
                                           (result "id" (str (* i i)))])) (range 25))
        cells (history/recent-cells messages)]
    (is (vector? cells))
    (is (= (mapv (fn [i] {:code (str i) :result (str (* i i))}) (range 5 25)) cells))))
