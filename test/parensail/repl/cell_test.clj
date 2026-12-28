(ns parensail.repl.cell-test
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

(deftest a-failed-form-is-data-and-explains-where-and-why
  (with-open [worker (repl/start "." {})]
    (let [run #(repl/evaluate worker %)]
      (is (= "Error: not an exception\nnil" (run "(println \"Error: not an exception\")")) "text alone is no failure")
      (is (= {:content "seen\nError: Declined." :printed "seen" :problem "Error: Declined." :failed {:cause "Declined."}}
             (run "(print \"seen\") (throw (ex-info \"Declined.\" {}))")))
      (is (= {:cause "why\n" :exit 3} (:failed (run "(sh! \"echo why; exit 3\")"))))
      (is (= {:cause "Own"} (:failed (run "(throw (ex-info \"Own\" {:exit :left :output {}}))"))))
      (is (= "Divide by zero" (get-in (run "(defn f [x] (/ x 0)) (f 1)") [:failed :cause])))
      (is (re-find #"\AExecution error \(ArithmeticException\) at user/f .*\nDivide by zero\z" (:content (run "(f 1)"))))
      (is (re-find #"\ASyntax error macroexpanding clojure.core/let .*\n\[x\] - failed: even-number-of-forms\?" (:content (run "(let [x] x)"))))
      (is (= "42" (run "(+ 40 2)")) "the REPL goes on"))))
