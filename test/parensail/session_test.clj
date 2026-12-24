(ns parensail.session-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.provider.http :as http]
            [parensail.session :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- cell [id code]
  {:index 0 :id id :function {:name "repl" :arguments (str (json/write-str {:code code}) "\n")}})

(defn- calls [& code]
  (http/sse {:choices [{:delta {:tool_calls code} :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(deftest a-long-running-task-keeps-its-goal-and-latest-tool-pair-without-resending-stale-output
  (http/with-provider :openai-chat
    [(calls (cell "a" "(apply str (repeat 200 \\x))"))
     (calls (cell "b" "(inc 41)"))
     (answer "42")]
    (fn [connection requests]
      (let [s (session/open-session {:connection connection :workspace "." :model "model-a"
                                     :tool-history-chars 100 :interactive? true :event! identity})]
        (try
          (session/prompt! s "Keep this goal")
          (let [[system user assistant result :as messages] (get-in (last @requests) [:body :messages])]
            (is (= 4 (count messages)))
            (is (= "system" (:role system)))
            (is (= "Keep this goal" (:content user)))
            (is (= "b" (get-in assistant [:tool_calls 0 :id]) (:tool_call_id result)))
            (is (= "42" (:content result)))
            (is (= ["a" "b"] (mapv :tool_call_id (filter :tool_call_id (:messages @(:state s)))))))
          (finally ((:close! s))))))))

(deftest a-fresh-worker-can-recover-evicted-evidence-without-repeating-a-write
  (let [root (.toFile (Files/createTempDirectory "recall" (make-array FileAttribute 0)))
        workspace (doto (io/file root "project") .mkdir)
        settings {:workspace workspace :model "m" :interactive? true :save? true
                  :state-dir (io/file root "sessions") :event! identity :tool-history-chars 50}]
    (try
      (http/with-provider :openai-chat
        [(calls (cell "a" "(do (spit \"counter\" \"1\" :append true) (print \"trace T92\"))"))
         (calls (cell "b" "(+ 2 3)"))
         (answer "Found a trace.")
         (calls (cell "c" "(-> (session/recall \"trace\" {:before 4 :role \"tool\"}) first :index session/recall :content)"))
         (answer "T92")]
        (fn [connection requests]
          (let [opts (assoc settings :connection connection)
                first-session (session/open-session opts)]
            (try (session/prompt! first-session "Trace the write")
                 (finally ((:close! first-session))))
            (let [next-session (session/open-session (assoc opts :resume (:id first-session)))]
              (try
                (session/prompt! next-session "Which identifier?")
                (is (not (str/includes? (pr-str (get-in @requests [3 :body :messages])) "T92")))
                (is (str/includes? (:content (peek (get-in @requests [4 :body :messages]))) "trace T92"))
                (is (= "1" (slurp (io/file workspace "counter"))))
                (finally ((:close! next-session))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest an-interactive-persistent-task-keeps-working-after-an-ungranted-host-operation
  (let [root (.toFile (Files/createTempDirectory "unattended" (make-array FileAttribute 0)))
        file (io/file root "result")
        blocked (io/file root "blocked")]
    (try
      (http/with-provider :openai-chat
        [(calls (cell "a" "(project/run \"sh\" \"-c\" \"printf hello > result\")"))
         (calls (cell "b" "(host/run \"touch\" \"blocked\")"))
         (calls (cell "c" "(:out (project/run \"cat\" \"result\"))"))
         (answer "done")]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace root :model "model-a"
                                         :commands true :interactive? true :event! identity
                                         :approve (fn [_] (throw (AssertionError. "Unexpected prompt")))})]
            (try
              (session/prompt! s "work" (java.time.Duration/ofSeconds 30))
              (is (= "hello" (slurp file)))
              (is (not (.exists blocked)))
              (let [[_ refusal result] (filter :tool_call_id (get-in (last @requests) [:body :messages]))]
                (is (str/includes? (:content refusal) "unattended"))
                (is (= "\"hello\"" (:content result))))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest resuming-after-a-host-refusal-never-replays-a-completed-write
  (let [root (.toFile (Files/createTempDirectory "resume" (make-array FileAttribute 0)))
        project (io/file root "project")
        file (io/file project "work")
        tool (calls (cell "a" "(spit \"work\" \"done\" :append true)")
                    (assoc (cell "b" "(host/run \"/bin/rm\" \"work\")") :index 1))]
    (.mkdir project)
    (try
      (http/with-provider :openai-chat [tool (answer "recovered") (answer "next")]
        (fn [connection requests]
          (let [settings {:connection connection :workspace project :model "initial-model" :commands true
                          :interactive? true :event! identity :approve (constantly false)
                          :save? true :state-dir (io/file root "sessions")}
                first-session (session/open-session settings)]
            (try
              (session/set-model! first-session "switched-model")
              (is (thrown-with-msg? Exception #"declined" (session/prompt! first-session "write once")))
              (finally ((:close! first-session))))
            (let [next-session (session/open-session (assoc settings :resume :latest))]
              (try
                (is (= 1 (count @requests)))
                (is (:interrupted? @(:state next-session)))
                (session/prompt! next-session "inspect, don't retry")
                (session/set-model! next-session "other-model")
                (session/prompt! next-session "which model?")
                (is (= "done" (slurp file)))
                (let [[_ second third] (map :body @requests)]
                  (is (= ["a" "b"] (vec (keep :tool_call_id (:messages second)))))
                  (is (= "switched-model" (:model second)))
                  (is (str/includes? (get-in second [:messages 0 :content]) "switched-model"))
                  (is (str/includes? (get-in third [:messages 0 :content]) "other-model")))
                (finally ((:close! next-session))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
