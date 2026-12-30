(ns parensail.image.life-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [parensail.image.life :as life]))

(defn- after
  "The verdict after signals: a number of seconds that pass, a stage or a sign."
  [conditions & signals]
  (life/verdict (reduce (fn [now signal]
                          (cond (number? signal) (life/passed now (* 1000 signal))
                                (string? signal) (life/stage now signal)
                                :else (life/sign now (merge {:cpu 0 :spent 0 :drawn? nil} signal))))
                        life/begin signals)
                conditions))

(def ^:private works {:spent 900000000})
(def ^:private second-of-work 1000000000)

(deftest a-process-is-given-up-only-for-silence-a-loop-or-an-endless-wait
  (are [verdict conditions signals] (= verdict (apply after conditions signals))
    ;; However long a start takes, a sign of life is enough while it computes.
    nil {:awaited? true} [29]
    :silent {:awaited? true} [31]
    nil {:awaited? true} (concat (repeat 500 29) [works])
    nil {:awaited? true} (interleave (repeat 100 20) (repeat works))
    ;; Only computing time makes a loop, and each stage begins a new count.
    nil {:changed? true} [600 {:cpu (* 4 second-of-work)}]
    :loops {:changed? true} [6 {:cpu (* 6 second-of-work)}]
    nil {:changed? true} [6 {:cpu (* 6 second-of-work)} "change 2 of 3"]
    ;; The release has no loops, but it can have a very long chat to work on.
    nil {:changed? false} [6 {:cpu (* 6 second-of-work)}]
    ;; Signs alone are not enough when the core waits for a stage.
    :rests {:awaited? true} (interleave (repeat 4 10) (repeat {}))
    nil {:awaited? true} [20 {} "program loaded" 20 {}]
    nil {:awaited? false} (interleave (repeat 100 10) (repeat {}))
    ;; An open interface must also draw.
    nil {} (interleave (repeat 100 10) (repeat {:drawn? true}))
    nil {} [{:drawn? true} 20 {:drawn? false} 9 {:drawn? false}]
    :frozen {} [{:drawn? true} 20 {:drawn? false} 11 {:drawn? false}]))

(deftest the-end-of-a-process-names-the-reason-and-the-stage
  (is (str/includes? (life/explain (life/stage life/begin "change 2 of 3, a/b") :loops) "change 2 of 3, a/b"))
  (is (every? #(seq (life/explain life/begin %)) [:loops :silent :frozen :rests])))
