(ns parensail.review-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.review :as review]))

(defn- entry [job]
  {:model "offline" :task "Check results" :job job})

(defn- operation [jobs name options]
  (get-in (review/operations (merge {:event! (constantly nil)} options) jobs)
          [(str "agent/" name) :invoke]))

(defn- result [f]
  (deref f 5000 ::timeout))

(deftest stop-releases-active-slots-but-preserves-finished-reports
  (let [gate (promise)
        active (vec (repeatedly 3 #(future @gate)))
        report (future "Found a discrepancy.")
        jobs (atom (zipmap ["a" "b" "c" "done"] (map entry (conj active report))))
        other (atom {"independent" (entry (future @gate))})
        spawn (operation jobs "spawn" {:approve (constantly false)})
        request {"model" "offline" "task" "Inspect"}]
    (try
      (is (= "Found a discrepancy." (result report)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"limit 4" (spawn request)))
      (review/cancel! jobs)
      (review/cancel! jobs)
      (is (every? future-cancelled? active))
      (is (= ["done"] (keys @jobs)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"declined" (spawn request)))
      (is (= "Found a discrepancy." ((operation jobs "await" {}) "done")))
      (is (empty? @jobs))
      (deliver gate "Other session")
      (is (= "Other session" ((operation other "await" {}) "independent")))
      (finally (deliver gate nil)))))

(deftest approval-that-outlives-stop-cannot-launch-a-review
  (let [jobs (atom {})
        asked (promise)
        answer (promise)
        spawn (operation jobs "spawn" {:approve (fn [_] (deliver asked true) @answer)})
        caller (future
                 (try (spawn {"model" "offline" "task" "Inspect"})
                      (catch clojure.lang.ExceptionInfo e (:cancelled (ex-data e)))))]
    (try
      (when (is (= true (result asked)))
        (review/cancel! jobs)
        (deliver answer true)
        (is (= true (result caller)))
        (is (empty? @jobs)))
      (finally (deliver answer false) (review/cancel! jobs)))))

(deftest stop-during-await-is-a-handled-cancellation
  (let [gate (promise)
        started (promise)
        interrupted (promise)
        job (future
              (try
                (deliver started true)
                @gate
                (catch InterruptedException _ (deliver interrupted true))))
        jobs (atom {"running" (entry job)})
        collect (operation jobs "await" {:event! (fn [_] (review/cancel! jobs))})]
    (try
      (is (= true (result started)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cancelled" (collect "running")))
      (is (= true (result interrupted)))
      (is (future-cancelled? job))
      (is (empty? @jobs))
      (finally (deliver gate nil)))))

(deftest interrupted-wait-does-not-discard-a-finished-report
  (let [report (future "Evidence")
        jobs (atom {"ready" (entry report)})
        collect (operation jobs "await" {:event! (fn [_] (throw (InterruptedException.)))})]
    (is (= "Evidence" (result report)))
    (is (thrown? InterruptedException (collect "ready")))
    (is (= "Evidence" ((operation jobs "await" {}) "ready")))))
