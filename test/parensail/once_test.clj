(ns parensail.once-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.once :refer [once]]))

(deftest an-interrupted-wait-does-not-break-the-value
  (let [go (promise) calls (atom 0) begun (promise)
        value (once #(do (swap! calls inc) (deliver begun true) @go :made))
        ended (promise)
        waiting (Thread/startVirtualThread #(deliver ended (try @value (catch InterruptedException _ :interrupted))))]
    @begun
    (is (realized? value))
    (.interrupt waiting)
    (is (= :interrupted (deref ended 5000 nil)))
    (deliver go true)
    (is (= [:made :made] [@value @value]))
    (is (= 1 @calls))))

(deftest a-failure-is-not-kept
  (let [results (atom [#(throw (ex-info "Not now." {})) (constantly 42)])
        value (once #((ffirst (swap-vals! results rest))))]
    (is (thrown-with-msg? Exception #"Not now" @value))
    (is (not (realized? value)))
    (is (= 42 @value))))
