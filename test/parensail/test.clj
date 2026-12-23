(ns parensail.test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests]]
            [parensail.proxy :as proxy]
            [parensail.repl :as repl])
  (:import [java.io BufferedReader StringReader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- stream [& choices]
  (BufferedReader.
   (StringReader.
    (str ": ping\n\n"
         (apply str (map #(str "data: " (json/write-str {:choices [%]}) "\n\n") choices))))))

(deftest interleaved-cells-run-in-request-order-with-their-own-arguments
  (let [fragment (fn [i args] {:index i :function {:arguments args}})
        begin (fn [i id] (-> (fragment i "{\"code\":\"") (assoc :id id) (assoc-in [:function :name] "repl")))
        r (stream {:delta {:tool_calls [(begin 0 "a") (begin 1 "b")]}}
                  {:delta {:tool_calls [(fragment 1 "x\"}") (fragment 0 "(def x 8)\"}")]}}
                  {:finish_reason "tool_calls"})
        calls (:tool_calls (proxy/read-turn r print))]
    (is (= [["a" "(def x 8)"] ["b" "x"]]
           (mapv (fn [call] [(:id call) (get (json/read-str (get-in call [:function :arguments])) "code")]) calls)))))

(deftest partial-tool-calls-never-run-after-disconnect-or-length-cutoff
  (let [chunk {:delta {:tool_calls [{:index 0 :id "a" :function {:name "repl" :arguments "{"}}]}}]
    (is (thrown-with-msg? Exception #"disconnected" (proxy/read-turn (stream chunk) print)))
    (is (thrown-with-msg? Exception #"length" (proxy/read-turn (stream chunk {:finish_reason "length"}) print)))))

(deftest credentials-require-a-local-or-encrypted-endpoint
  (is (thrown? Exception (proxy/connect "http://gateway.example.org" "test"))))

(deftest the-workspace-cannot-include-the-whole-user-account
  (is (thrown-with-msg? Exception #"home directory" (repl/start (System/getProperty "user.home")))))

(deftest workspace-cells-retain-definitions-after-errors-but-cannot-read-parent-or-change-git
  (let [root (.toFile (Files/createTempDirectory "parensail" (make-array FileAttribute 0)))
        workspace (io/file root "project")
        git (io/file workspace ".git")
        outside (io/file root "private")]
    (try
      (.mkdirs git)
      (spit outside "off limits")
      (with-open [worker (repl/start workspace)]
        (let [cell #(repl/evaluate worker %)]
          (cell "(def x 40)\n(spit \"answer\" (str (+ x 2)))")
          (is (= "42" (slurp (io/file workspace "answer"))))
          (is (str/starts-with? (cell "(+ x") "Error:"))
          (is (= "42" (cell "(+ x 2)")))
          (is (= "\"42\"" (cell "(:out (sh \"cat\" \"answer\"))")))
          (is (= "nil" (cell "(System/getenv \"CLIPROXYAPI_API_KEY\")")))
          (is (= "0" (cell "(:exit (sh \"git\" \"--version\"))")))
          (is (str/starts-with? (cell "(slurp \"../private\")") "Error:"))
          (is (str/starts-with? (cell "(spit \".git/config\" \"no\")") "Error:"))
          (is (not (.exists (io/file git "config"))))
          (is (str/ends-with? (cell "(apply str (repeat 20000 \\x))") "[output truncated]"))))
      (finally
        (doseq [f (reverse (file-seq root))] (io/delete-file f))))))

(defn -main [& _]
  (let [{:keys [fail error]} (run-tests 'parensail.test)]
    (shutdown-agents)
    (when (pos? (+ fail error)) (System/exit 1))))
