(ns parensail.workbench-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.project :as project]
            [parensail.provider.http :as http]
            [parensail.workbench :as workbench]))

(deftest closing-the-console-waits-for-the-active-status-read-to-release-its-resources
  (let [running (promise) stopping (promise) release (promise) closed (promise)
        bench (workbench/open {:workspace "."} (atom nil) #(deliver closed :late-refresh))]
    (with-redefs [project/status (fn [_]
                                   (deliver running true)
                                   (try @(promise)
                                        (catch InterruptedException e
                                          (deliver stopping true)
                                          (deref release 3000 false)
                                          (throw e))))]
      (try
        ((:workspace! bench))
        (is (true? (deref running 3000 false)))
        (future ((:close! bench)) (deliver closed :done))
        (is (true? (deref stopping 3000 false)))
        (is (not (realized? closed)))
        (deliver release true)
        (is (= :done (deref closed 3000 :timeout)))
        (finally (deliver release true) ((:close! bench)))))))

(deftest a-transient-catalog-failure-is-recoverable-without-request-spam-on-redraw
  (http/with-provider :openai-chat
    [(http/respond 503 {} "") (http/respond 200 {} "{\"data\":[{\"id\":\"tooling\",\"context_length\":75000}]}")]
    (fn [connection requests]
      (let [current (atom {:state (atom {:model "tooling"}) :policy (atom {:mode :workspace})})
            loaded (promise)
            bench (workbench/open {:workspace "." :connection connection} current #(deliver loaded :done))]
        (try
          (is (nil? (:window ((:view bench)))))
          (is (empty? @requests))
          ((:discover! bench))
          (is (= :done (deref loaded 5000 :timeout)))
          (dotimes [_ 30] ((:models bench)) ((:discover! bench)))
          (is (= 1 (count @requests)))
          (is (= ["tooling"] ((:list! bench))))
          (is (= 75000 (:window ((:view bench)))))
          (is (= ["tooling"] ((:models bench))))
          (is (= 2 (count @requests)))
          (finally ((:close! bench))))))))
