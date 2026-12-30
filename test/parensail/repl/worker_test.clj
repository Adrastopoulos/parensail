(ns parensail.repl.worker-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl]))

(deftest a-prelude-can-define-functions-and-printed-text-cannot-disguise-failure
  (with-open [worker (repl/start "." {})]
    (repl/run! worker "init" "(defn add-ten [n] (+ n 10))")
    (is (= "42" (repl/run! worker "eval" "(add-ten 32)")))
    (is (thrown-with-msg? Exception #"oops"
                          (repl/run! worker "eval" "(println :ok) (throw (Exception. \"oops\"))")))
    (is (= "Error: not an exception\nnil"
           (repl/run! worker "eval" "(println \"Error: not an exception\")")))))

(deftest a-command-that-failed-is-reported-unless-the-form-gave-an-answer-of-its-own
  (let [events (atom [])]
    (with-open [worker (repl/start "." {:event! #(swap! events conj %)
                                        :operations {"host/run" {:usage "" :invoke (fn [& _] {:exit 1 :out "ERROR: too old\ntotal 0\nnotes.txt\n"})}}})]
      (let [reported (fn [code]
                       (reset! events [])
                       (repl/evaluate worker code)
                       (mapv #(select-keys % [:exit :cause]) (filter #(= :unhandled (:type %)) @events)))
            old [{:exit 1 :cause "ERROR: too old"}]]
        (doseq [[code expected] [["(host/run \"download\")" old]
                                 ["(def result (host/run \"download\"))" old]
                                 ["(select-keys (host/run \"download\") [:exit])" old]
                                 ["(:out (host/run \"download\"))" old]
                                 ["[(sh \"true\") (host/run \"download\")]" old]
                                 ["(let [r (sh \"echo out; echo why >&2; exit 2\")] (println \"exit\" (:exit r)))" [{:exit 2 :cause "why"}]]
                                 ["(do (host/run \"download\") (sh \"true\") nil)" []]
                                 ["(if (zero? (:exit (host/run \"download\"))) :done :too-old)" []]
                                 ["(try (sh! \"echo no; exit 1\") (catch Exception _ nil))" []]
                                 ["(sh \"exit 1\")" []]
                                 ;; No match at the end of a line is no failure, but one before it, or an error, is.
                                 ["(sh \"echo 3 files; grep -c 'a; b' /dev/null | grep 7\")" []]
                                 ["(sh \"echo checked; which no-such-program\")" []]
                                 ["(sh \"echo built; false && grep x /dev/null\")" [{:exit 1 :cause "built"}]]
                                 ["(sh \"echo 'x; grep y'; exit 1\")" [{:exit 1 :cause "x; grep y"}]]
                                 ["(sh \"echo a; grep x /no/such/file\")" [{:exit 2 :cause "grep: /no/such/file: No such file or directory"}]]]]
          (is (= expected (reported code)) code))))))

(deftest the-first-command-that-failed-names-the-reason
  (let [events (atom [])
        cause (fn [worker code]
                (reset! events [])
                (let [result (repl/evaluate worker code)]
                  (:cause (or (:failed result) (first (filter #(= :unhandled (:type %)) @events))))))
        player "echo 'WARNING: old version'; echo 'ERROR: [youtube] The page needs to be reloaded'"
        reason "ERROR: [youtube] The page needs to be reloaded"
        after "ls: *.mp4: No such file or directory"
        shell (fn [f line] (str "(" f " " (pr-str line) ")"))
        fail-after (str "echo '" after "' >&2; exit 2")]
    (with-open [worker (repl/start "." {:event! #(swap! events conj %)})]
      (doseq [[code expected]
              [[(shell "sh" (str player " | tail -5; " fail-after)) reason]
               [(shell "sh" (str "(" player ") >&2; echo 1; " fail-after)) reason]
               [(str "(do " (shell "sh" (str player "; exit 1")) (shell "sh" fail-after) ")") (str reason "\n" after)]
               [(str "(do " (shell "sh" (str player "; exit 1")) (shell "sh!" fail-after) ")") (str reason "\n" after)]
               [(shell "sh" "echo 'passed: 3, failed: 0, error: 0'; echo 'cp: x: Permission denied' >&2; exit 1") "cp: x: Permission denied"]]]
        (is (= expected (cause worker code)) code)))))

(deftest a-failed-form-is-data-and-explains-where-and-why
  (with-open [worker (repl/start "." {})]
    (let [run #(repl/evaluate worker %)]
      (is (= "Error: not an exception\nnil" (run "(println \"Error: not an exception\")")) "text alone is no failure")
      (is (= {:content "seen\nError: Declined." :printed "seen" :problem "Error: Declined." :failed {:cause "Declined."}}
             (run "(print \"seen\") (throw (ex-info \"Declined.\" {}))")))
      (is (= {:cause "why" :exit 3} (:failed (run "(sh! \"echo why; exit 3\")"))))
      (is (= {:cause "Own"} (:failed (run "(throw (ex-info \"Own\" {:exit :left :output {}}))"))))
      (is (= "Divide by zero" (get-in (run "(defn f [x] (/ x 0)) (f 1)") [:failed :cause])))
      (is (re-find #"\AExecution error \(ArithmeticException\) at user/f .*\nDivide by zero\z" (:content (run "(f 1)"))))
      (is (re-find #"\ASyntax error macroexpanding clojure.core/let .*\n\[x\] - failed: even-number-of-forms\?" (:content (run "(let [x] x)"))))
      (is (= "42" (run "(+ 40 2)")) "the REPL goes on"))))
