(ns parensail.protocol.link-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.protocol.link :as link])
  (:import [java.nio.channels Channels Pipe]))

(defn- with-pair [core image f]
  (let [a (Pipe/open) b (Pipe/open)
        side (fn [^Pipe in ^Pipe out options]
               (link/open (Channels/newInputStream (.source in)) (Channels/newOutputStream (.sink out)) options))
        left (side a b core)
        right (side b a image)]
    (try (f left right)
         (finally (link/close! left) (link/close! right)))))

(deftest a-call-can-call-back-into-its-caller-and-keep-clojure-data-intact
  (let [right (promise)]
    (with-pair {:calls {:double #(* 2 %)}}
      {:calls {:work (fn [n] {:kinds #{:a} :text "é\n界" :value (link/call! @right :double n)})}}
      (fn [core image]
        (deliver right image)
        (is (= {:kinds #{:a} :text "é\n界" :value 42} (link/call! core :work 21)))))))

(deftest cancelling-the-outer-call-stops-nested-work-on-both-sides-before-it-returns
  (let [right (promise) started (promise) order (atom [])
        note! #(swap! order conj %)]
    (with-pair {:calls {:slow (fn []
                                (deliver started true)
                                (try (Thread/sleep 60000)
                                     (catch InterruptedException e (note! :core-cleaned) (throw e))))}}
      {:calls {:turn (fn []
                       (try (link/call! @right :slow)
                            (catch InterruptedException e (note! :image-cleaned) (throw e))))}}
      (fn [core image]
        (deliver right image)
        (let [outcome (promise)
              caller (Thread/startVirtualThread
                      #(deliver outcome (try (link/call! core :turn)
                                             (catch InterruptedException _ (note! :returned) :stopped))))]
          (is (true? (deref started 3000 nil)))
          (.interrupt caller)
          (is (= :stopped (deref outcome 3000 nil)))
          (is (= [:core-cleaned :image-cleaned :returned] @order)))))))

(deftest a-call-that-closes-its-own-link-still-runs-to-its-end
  (let [left (promise) finished (promise) reason (promise)]
    (with-pair {:on-close #(deliver reason [%])
                :calls {:restart (fn []
                                   (link/close! @left)
                                   (deliver finished (try (Thread/sleep 20) :done (catch InterruptedException _ :interrupted))))}}
      {}
      (fn [core image]
        (deliver left core)
        (is (= {:closed true} (try (link/call! image :restart) (catch clojure.lang.ExceptionInfo e (ex-data e)))))
        (is (= :done (deref finished 3000 nil)))
        (is (= [nil] (deref reason 3000 nil)))))))

(deftest an-error-keeps-its-message-and-flags-but-a-defect-is-marked
  (with-pair {}
    {:calls {:refuse (fn [] (throw (ex-info "Declined." {:declined true :client (Object.)})))
             :broken (fn [] (/ 1 0))
             :unprintable (fn [] (Object.))}}
    (fn [core _]
      (let [failed (fn [op] (try (link/call! core op) (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)])))]
        (is (= ["Declined." {:declined true}] (failed :refuse)))
        (is (= {:defect true} (second (failed :broken))))
        (is (re-find #"Unavailable" (first (failed :missing))))))))

(deftest one-way-messages-stay-in-order-and-a-dead-peer-releases-every-waiting-call
  (let [seen (atom []) done (promise) reason (promise)]
    (with-pair {:on-close #(deliver reason [%])}
      {:calls {:hang (fn [] (Thread/sleep 60000))}
       :tells {:n (fn [n] (swap! seen conj n) (when (= n 499) (deliver done true)))}}
      (fn [core image]
        (dotimes [n 500] (link/tell! core :n n))
        (is (true? (deref done 3000 nil)))
        (is (= (range 500) @seen))
        (let [waiting (future (try (link/call! core :hang) (catch clojure.lang.ExceptionInfo e (ex-data e))))]
          (Thread/sleep 50)
          (link/close! image)
          (is (= {:closed true} (deref waiting 3000 nil))))
        (is (some? (deref reason 3000 nil)))
        (is (false? (link/tell! core :n 1)))))))
