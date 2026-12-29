(ns parensail.repl.host-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest the-workspace-cannot-include-the-whole-user-account
  (is (thrown-with-msg? Exception #"home directory" (repl/start (System/getProperty "user.home") {}))))

(deftest workspace-cells-retain-definitions-after-errors-but-cannot-read-parent-or-change-git
  (let [root (.toFile (Files/createTempDirectory "parensail" (make-array FileAttribute 0)))
        workspace (io/file root "project")
        git (io/file workspace ".git")
        outside (io/file root "private")]
    (try
      (.mkdirs git)
      (spit outside "off limits")
      (with-open [worker (repl/start workspace {})]
        (let [cell #(repl/text (repl/evaluate worker %))]
          (cell "(def x 40)\n(spit \"answer\" (str (+ x 2)))")
          (is (= "42" (slurp (io/file workspace "answer"))))
          (is (str/starts-with? (cell "(+ x") "Syntax error reading source"))
          (is (= "42" (cell "(+ x 2)")))
          (is (= "\"42\"" (cell "(:out (sh \"cat\" \"answer\"))")))
          (is (= "nil" (cell "(System/getenv \"PARENSAIL_API_KEY\")")))
          (is (= "0" (cell "(:exit (sh \"git\" \"--version\"))")))
          (is (= "\"42 42\"" (cell "(:out (sh/sh \"printf '%s ' $(cat answer); cat answer\"))")))
          (is (= "\"$(cat answer)\"" (cell "(:out (sh \"printf\" \"%s\" \"$(cat answer)\"))")))
          (is (:failed (repl/evaluate worker "(slurp \"../private\")")))
          (is (:failed (repl/evaluate worker "(spit \".git/config\" \"no\")")))
          (is (not (.exists (io/file git "config"))))
          (let [text (cell "(do (run! println (range 100000)) :end)")]
            (is (str/starts-with? text "0\n1\n"))
            (is (str/ends-with? text "99998\n99999\n:end"))
            (is (re-find #"bytes omitted" text)))
          (is (= (str (.repeat "x" 20000) "\n:end") (cell "(do (println (.repeat \"x\" 20000)) :end)"))
              "A little more than the limit costs less than another request for it.")))
      (finally
        (doseq [f (reverse (file-seq root))] (io/delete-file f))))))

(deftest a-failed-command-cannot-publish-its-partial-output-as-the-answer
  (with-open [worker (repl/start "." {:read-only? true})]
    (let [cell #(repl/text (repl/evaluate worker %))]
      (is (= "9" (cell "(apply + (json/read-str (sh! \"printf\" \"[2,3,4]\")))")))
      (is (str/includes? (cell "(sh! \"printf 42; echo incomplete >&2; exit 4\") (def published 42)") "exited 4: incomplete"))
      (is (= "nil" (cell "(resolve 'published)"))))))

(deftest offered-operations-are-discoverable-under-the-names-that-call-them
  (let [calls (atom [])
        operation (fn [usage f] {:usage usage :invoke (fn [& args] (swap! calls conj (vec args)) (apply f args))})
        operations {"session/info" (operation "(session/info) current session" (fn [] {:id "s1"}))
                    "session/recall" (operation "(session/recall n) read one" (fn [n] {:index n}))
                    "runtime/info" (operation "(runtime/info) running code" (fn [] {:mode "test"}))
                    "project/run" (operation "(project/run command & args)"
                                             (fn [& _] (throw (ex-info "Declined." {}))))}]
    (with-open [worker (repl/start "." {:operations operations})]
      (let [cell #(repl/text (repl/evaluate worker %))]
        (is (= "([project (run)] [runtime (info)] [session (info recall)])"
               (cell "(for [n '[project runtime session]] [(ns-name (find-ns n)) (sort (keys (ns-publics n)))])")))
        (is (= "#'session/info" (cell "(resolve 'session/info)")))
        (is (= "\"(session/info) current session\"" (cell "(:doc (meta #'session/info))")))
        (is (str/includes? (cell "(require 'clojure.repl) (clojure.repl/doc session/recall)")
                           "(session/recall n) read one"))
        (is (= "session" (cell "(ns-name (get (ns-aliases 'user) 'session))")))
        (is (= "[nil nil]" (cell "[(find-ns 'web) (resolve 'session/delete)]")))
        (is (empty? @calls) "Discovery does not reach the host.")
        (is (= "[{:id \"s1\"} {:index 3} {:mode \"test\"}]"
               (cell "[(session/info) ((ns-resolve 'session 'recall) 3) (runtime/info)]")))
        (is (= "[{:index \"session/info\"} {:index \"session/info\"} {:index \"a.b/c\"}]"
               (cell "[(session/recall session/info) (session/recall #'session/info) (session/recall 'a.b/c)]")))
        (is (= "[{:index \"sh\"} {:index \"file/edit\"}]" (cell "(mapv session/recall [sh file/edit])")))
        (is (= "{:id \"s1\"}" (cell "(ns elsewhere) (session/info)")))
        (is (= "Error: Usage: (session/recall n) read one" (cell "(session/recall)")))
        (is (= "Error: Declined." (cell "(project/run \"true\")")))
        (is (= [[] [3] [] ["session/info"] ["session/info"] ["a.b/c"] ["sh"] ["file/edit"] [] [] ["true"]]
               @calls))))))

(deftest the-person-shares-definitions-with-the-agent-and-does-not-wait-for-its-cell
  (let [started (promise)
        go (promise)
        operations {"gate/wait" {:usage "(gate/wait)" :invoke (fn [] (deliver started true) (deref go 10000 "late"))}
                    "gate/open" {:usage "(gate/open)" :invoke (fn [] (deliver go "opened") "done")}}]
    (with-open [worker (repl/start "." {:operations operations})]
      (is (= "#'user/price" (repl/evaluate worker "person" "(defn price [c p] (quot (+ (* c (- 100 p)) 50) 100))")))
      (let [cell (future (repl/evaluate worker "(println \"agent\") [(gate/wait) (price 1990 15)]"))]
        (is (true? (deref started 10000 false)))
        (is (= "person\n\"done\"" (repl/evaluate worker "person" "(println \"person\") (gate/open)")))
        (is (= "agent\n[\"opened\" 1692]" (deref cell 10000 :late))))
      (is (= "\"done\"" (repl/evaluate worker "person" "@(future (gate/open))"))))))

(deftest commands-of-one-cell-run-at-the-same-time-with-a-command-policy
  (let [both (java.util.concurrent.CountDownLatch. 2)
        operations {"policy/check" {:usage "(policy/check)" :invoke (fn [& _] (.countDown both) (.await both 20 java.util.concurrent.TimeUnit/SECONDS))}}]
    (with-open [worker (repl/start "." {:operations operations})]
      (is (= "[\"a\" \"b\"]" (repl/evaluate worker "(vec (pmap #(:out (sh \"printf\" %)) [\"a\" \"b\"]))")))
      (is (zero? (.getCount both))))))

(deftest what-a-cell-leaves-behind-cannot-ask-the-host-later
  (with-open [worker (repl/start "." {:operations {"gate/open" {:usage "" :invoke (constantly 1)}}})]
    (repl/evaluate worker "(def go (promise)) (def late (future @go (gate/open)))")
    (is (str/includes? (:problem (repl/evaluate worker "(do (deliver go 1) @late)")) "has ended"))))

(deftest the-end-of-the-process-ends-both-evaluations
  (with-open [worker (repl/start "." {})]
    (let [cell (future (try (repl/evaluate worker "(Thread/sleep 60000)") (catch Exception e (ex-message e))))]
      (is (thrown-with-msg? Exception #"process ended" (repl/evaluate worker "person" "(System/exit 0)")))
      (is (re-find #"process ended" (str (deref cell 10000 :late)))))))

(deftest closing-a-worker-cleans-private-scratch-even-after-the-worktree-disappears
  (let [dir (.toFile (Files/createTempDirectory "detached" (make-array FileAttribute 0)))
        worker (repl/start dir {})
        private-dir (io/file (:scratch worker))]
    (try
      (with-open [w worker]
        (is (= "nil" (repl/evaluate w "(spit (io/file (System/getProperty \"java.io.tmpdir\") \"review\") \"private\")")))
        (is (= "private" (slurp (io/file private-dir "review"))))
        (io/delete-file dir))
      (is (not (.exists private-dir)))
      (finally (io/delete-file dir true)))))

(deftest a-reviewer-can-inspect-the-workspace-but-cannot-edit-it
  (let [root (.toFile (Files/createTempDirectory "review" (make-array FileAttribute 0)))
        file (io/file root "input")]
    (try
      (spit file "original")
      (with-open [worker (repl/start root {:read-only? true})]
        (is (:failed (repl/evaluate worker "(spit \"input\" \"changed\")")))
        (is (= "\"original\"" (repl/evaluate worker "(slurp \"input\")"))))
      (finally (io/delete-file file) (io/delete-file root)))))
