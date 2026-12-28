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

(deftest a-value-in-the-place-of-a-function-says-so-without-jvm-internals
  (with-open [worker (repl/start "." {})]
    (is (thrown-with-msg? Exception #"^Error: java\.lang\.Long is not a function\. A form calls its first item, as in \(\+ 1 1\)\.$"
                          (repl/run! worker "eval" "(1 + 1)")))
    (is (thrown-with-msg? Exception #"^Error: class java\.lang\.String cannot be cast to class java\.lang\.Number$"
                          (repl/run! worker "eval" "(+ \"a\" 1)")))))
