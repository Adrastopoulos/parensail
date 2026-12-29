(ns parensail.agent.recall-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]
            [parensail.agent.recall :as recall])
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
  (is (= [{:index 5 :title "Check result" :excerpt "visible result"}] (recall/recent messages)))
  (is (= "visible result" (:content (recall/lookup messages (:index (first (recall/recent messages)))))))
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

(defn- check-replay [messages check]
  (let [root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "recall-" (make-array FileAttribute 0)))]
    (try
      (check messages)
      (let [settings {:workspace (doto (io/file root "project") .mkdir) :state-dir (io/file root "state")}
            id (with-open [store (history/open-session settings nil)]
                 (history/save! store {:model "offline" :messages messages})
                 (:id store))]
        (with-open [store (history/open-session settings id)]
          (check (:messages (:snapshot store)))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest only-visible-content-before-and-after-resume
  (let [call {:id "t" :type "function" :function {:name "repl" :arguments "{\"code\":\"sealed\",\"title\":\"Check result\"}"}}
        messages [(user "visible goal")
                  {:role "assistant" :content "" :tool_calls [(assoc call :id "skip")]}
                  (with-meta {:role "assistant" :content "visible progress" :tool_calls [call]
                              :reasoning_content "sealed" :script "sealed"} {:raw "sealed"})
                  {:role "tool" :tool_call_id "skip" :content "sealed" :skipped? true}
                  {:role "tool" :tool_call_id "t" :content "visible result"}]
        messages (into messages (repeat 12 (user "updated goal")))]
    (check-replay messages check-visible)))

(defn- call [id arguments]
  {:id id :type "function" :function {:name "repl" :arguments arguments}})

(deftest recent-matches-only-the-current-batch
  (let [result {:role "tool" :tool_call_id "a" :content "{:exit 0 :title fake}" :title "sealed"}
        messages [{:role "system" :content "sealed"}
                  {:role "assistant" :content "" :tool_calls [(call "a" "{\"title\":\"First\"}")]}
                  result (user "sealed")
                  {:role "assistant" :content "" :reasoning_content "sealed"
                   :tool_calls [(call "a" "{\"title\":\"Next\\nstep\"}")
                                (call "b" "{\"title\":\"sealed\"}")
                                (call "c" "{\"title\":\"Last\"}")]}
                  result (assoc result :tool_call_id "b" :skipped? true)
                  (assoc result :tool_call_id "c" :content "done")]]
    (is (= [{:index 3 :title "First" :excerpt "{:exit 0 :title fake}"}
            {:index 6 :title "Next step" :excerpt "{:exit 0 :title fake}"}
            {:index 8 :title "Last" :excerpt "done"}]
           (recall/recent messages)))
    (check-replay
     (assoc messages 0 (user "goal"))
     (fn [trace]
       (let [page (recall/recent trace 2 {"before" 9})
             older (recall/recent trace 2 {:before (:index (first page))})]
         (is (= [6 8] (mapv :index page)))
         (is (= [3] (mapv :index older)))
         (is (= [[3 "First"] [6 "Next step"]]
                (mapv (juxt :index :title) (recall/recent trace 2 {"before" 8}))))
         (is (= "done" (:content (recall/lookup trace (:index (peek page))))))
         (is (= [] (recall/recent trace 2 {:before 1}))))))))

(deftest invalid-recent-filters
  (doseq [opts [nil [] {:role "tool"} {"role" "user"} {:unknown 1} {:x/before 1}
                {:before 1 "before" 1} {:before 0} {"before" 2} {:before nil}
                {:before 1.5} {:before "1"}]]
    (is (thrown? clojure.lang.ExceptionInfo (recall/recent [] 1 opts)))))

(deftest recent-safe-labels-and-excerpts
  (let [prefix (.repeat "a" 159)
        text (str prefix "🌊" (.repeat "x" 50000))
        entry (fn [c] (first (recall/recent [{:role "assistant" :tool_calls [c]}
                                             {:role "tool" :tool_call_id "x" :content text}])))]
    (doseq [c [(call "x" nil) (call "x" "{\"title\":42}") (call "x" "{\"title\":\" \"}")
               (call "x" "{\"title\":\"sealed\"} trailing") (call "x" "{\"code\":\"sealed\"}")
               (assoc-in (call "x" "{\"title\":\"sealed\"}") [:function :name] "other")]]
      (is (= "REPL" (:title (entry c)))))
    (is (= {:index 2 :title (str prefix "…") :excerpt (str prefix "…")}
           (entry (call "x" (str "{\"title\":\"" text "\"}")))))))

(deftest recent-count-and-visibility
  (let [messages (conj (vec (repeat 21 {:role "tool" :content "ok"}))
                       {:role "tool" :content "  "} {:role "tool" :content nil})]
    (is (= [] (recall/recent [])))
    (is (vector? (recall/recent messages)))
    (is (= (range 14 22) (map :index (recall/recent messages))))
    (is (= (range 2 22) (map :index (recall/recent messages 20))))
    (is (= [21] (mapv :index (recall/recent messages 1))))
    (doseq [n [nil 0 -1 21 1.5 "2"]]
      (is (thrown? clojure.lang.ExceptionInfo (recall/recent messages n))))
    (is (thrown? clojure.lang.ExceptionInfo (recall/recent nil)))))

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
