(ns parensail.ui.workbench-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.provider :as provider]
            [parensail.provider.http :as http]
            [parensail.ui.workbench :as workbench]))

(deftest closing-the-console-waits-for-the-active-status-read-to-release-its-resources
  (let [running (promise) stopping (promise) release (promise) closed (promise)
        status (fn [_]
                 (deliver running true)
                 (try @(promise)
                      (catch InterruptedException e
                        (deliver stopping true)
                        (deref release 3000 false)
                        (throw e))))
        bench (workbench/open {:session (atom {:settings {:workspace "."}}) :status status :catalog (constantly [])
                               :refresh! #(deliver closed :late-refresh)})]
    (try
      ((:workspace! bench))
      (is (true? (deref running 3000 false)))
      (future ((:close! bench)) (deliver closed :done))
      (is (true? (deref stopping 3000 false)))
      (is (not (realized? closed)))
      (deliver release true)
      (is (= :done (deref closed 3000 :timeout)))
      (finally (deliver release true) ((:close! bench))))))

(deftest a-transient-catalog-failure-is-recoverable-without-request-spam-on-redraw
  (http/with-provider :openai-chat
    [(http/respond 503 {} "") (http/respond 200 {} "{\"data\":[{\"id\":\"tooling\",\"context_length\":75000}]}")]
    (fn [connection requests]
      (let [current (atom {:state (atom {:model "tooling"}) :settings {:workspace "."} :policy (atom {:mode :workspace})})
            loaded (promise)
            bench (workbench/open {:session current :status (constantly nil) :refresh! #(deliver loaded :done)
                                   :catalog #(provider/catalog connection)})]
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
