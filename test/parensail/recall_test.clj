(ns parensail.recall-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.history :as history]
            [parensail.recall :as recall])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- user [text] {:role "user" :content text})

(deftest literal-unicode-and-exact-readback
  (let [text "ΔΟΚΙΜΉ\nÉcole\t東京 🧭 [x].*+$\\E"
        messages [(user text)]]
    (is (= [{:index 1 :role "user" :excerpt "ΔΟΚΙΜΉ École 東京 🧭 [x].*+$\\E"}]
           (recall/lookup messages "δοκιμή\néCOLE")))
    (is (= [1] (mapv :index (recall/search messages "🧭 [X].*+$\\E"))))
    (is (= [] (recall/search messages "É.*東京")))
    (is (= {:index 1 :role "user" :content text} (recall/lookup messages 1)))))

(deftest search-is-bounded-and-snapshot-local
  (let [messages (mapv #(user (str "shard " %)) (range 12))
        current (conj messages (user "Correction: ignore shard 3"))]
    (is (= (vec (range 12 2 -1)) (mapv :index (recall/search messages "shard"))))
    (is (= [13 4] (mapv :index (recall/lookup current "shard 3"))))
    (is (= [4] (mapv :index (recall/lookup messages "shard 3"))))
    (is (= [] (recall/search [] "none")))))

(deftest huge-result-has-a-bounded-single-line-excerpt
  (let [padding (.repeat "🌊" 50000)
        text (str padding "trace\u2028T92\r\n" padding)
        messages [{:role "tool" :content text}]
        excerpt (:excerpt (first (recall/search messages "t92")))]
    (is (str/includes? excerpt "trace T92"))
    (is (<= (count excerpt) 162))
    (is (not (re-find #"\R" excerpt)))
    (is (= excerpt (String. (.getBytes excerpt "UTF-8") "UTF-8")))
    (is (<= (count (:excerpt (first (recall/search messages padding)))) 162))
    (is (= text (:content (recall/read-message messages 1))))))

(defn- check-visible [messages]
  (let [page (recall/lookup messages "goal" {"before" 18 "role" "user"})
        cursor (:index (peek page))]
    (is (= (range 17 7 -1) (map :index page)))
    (is (= page (recall/search messages "goal" {:role "user"})))
    (is (= [7 6 1] (mapv :index (recall/search messages "goal" {:before cursor :role "user"}))))
    (is (= [] (recall/lookup messages "goal" {:before 1}))))
  (is (= [3] (mapv :index (recall/lookup messages "visible" {"role" "assistant" :before 5}))))
  (is (= [5] (mapv :index (recall/search messages "visible" {:role "tool"}))))
  (is (= [] (recall/search messages "sealed" {"before" 6})))
  (is (= [] (recall/search messages "sealed")))
  (is (= [{:index 5 :role "tool" :excerpt "visible result"}
          {:index 3 :role "assistant" :excerpt "visible progress"}
          {:index 1 :role "user" :excerpt "visible goal"}]
         (recall/search messages "visible")))
  (let [result (recall/read-message messages 3)]
    (is (= {:role "assistant" :index 3 :content "visible progress"} result))
    (is (nil? (meta result))))
  (doseq [i [2 4]]
    (is (thrown? clojure.lang.ExceptionInfo (recall/lookup messages i)))))

(deftest only-visible-content-before-and-after-resume
  (let [call {:id "t" :type "function" :function {:name "repl" :arguments "{\"code\":\"sealed\"}"}}
        messages [(user "visible goal")
                  {:role "assistant" :content "" :tool_calls [(assoc call :id "skip")]}
                  (with-meta {:role "assistant" :content "visible progress" :tool_calls [call]
                              :reasoning_content "sealed" :script "sealed"} {:raw "sealed"})
                  {:role "tool" :tool_call_id "skip" :content "sealed" :skipped? true}
                  {:role "tool" :tool_call_id "t" :content "visible result"}]
        messages (into messages (repeat 12 (user "updated goal")))
        root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "recall-" (make-array FileAttribute 0)))]
    (try
      (check-visible messages)
      (let [settings {:workspace (doto (io/file root "project") .mkdir) :state-dir (io/file root "state")}
            id (with-open [store (history/open-session settings nil)]
                 (history/save! store {:model "offline" :messages messages})
                 (:id store))]
        (with-open [store (history/open-session settings id)]
          (check-visible (:messages (:snapshot store)))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest invalid-filters-never-widen-search
  (let [messages [(user "goal")]]
    (doseq [opts [nil [] false {:unknown true} {"other" 1} {:x/role "user"}
                  {:before 2 "before" 2} {"role" "tool" :role "user"}
                  {:before 0} {"before" 3} {:before nil} {:before 1.5} {:before "1"}
                  {:role nil} {:role :user} {"role" "system"} {:role "User"}]]
      (is (thrown? clojure.lang.ExceptionInfo (recall/lookup messages "goal" opts))))
    (is (thrown? clojure.lang.ExceptionInfo (recall/lookup messages 1 {:role "tool"})))))

(deftest invalid-or-hidden-positions
  (let [messages [{:role "system" :content "sealed"} {:role "script" :content "sealed"}
                  {:role "assistant" :content [{:thinking "sealed"}]} (user "ok")]]
    (is (= [] (recall/search messages "sealed")))
    (doseq [value [nil false {} 0 -1 1 2 3 5 1.5 999999999999999999999N "" "  "]]
      (is (thrown? clojure.lang.ExceptionInfo (recall/lookup messages value))))
    (is (thrown? clojure.lang.ExceptionInfo (recall/search messages 4)))
    (doseq [index ["4" 4.0 nil]]
      (is (thrown? clojure.lang.ExceptionInfo (recall/read-message messages index))))
    (is (thrown? clojure.lang.ExceptionInfo (recall/search nil "text")))))
