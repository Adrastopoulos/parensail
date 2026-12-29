(ns parensail.ui.interaction-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.emulator :refer [await!]]
            [parensail.ui.client :as client]
            [parensail.session.history :as history]
            [parensail.ui.interaction :as interaction]
            [parensail.session.core :as session]
            [parensail.ui.terminal :as terminal]
            [parensail.ui.views :as views])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ThreadFactory ThreadPoolExecutor TimeUnit]))

(defn- interface []
  (terminal/open (terminal/virtual 80 24) (constantly []) (constantly nil) (constantly nil)
                 {:inline? true :paint! (constantly nil) :print! (constantly nil)}))

(deftest a-correction-withdraws-an-open-request-and-reaches-the-same-turn
  (doseq [correction-first? [true false]]
    (with-open [ui (interface)]
      (let [app (interaction/begin ui {})
            told (atom []) ready (promise) go (promise) result (promise)]
        (try
          (with-redefs [client/tell! (fn [& message] (when (= :withdraw (first message)) (swap! told conj (vec message))))]
            (interaction/enqueue! app "original" :steer
                                  #(do (deliver ready true) @go (deliver result (interaction/steer! app))))
            (is (true? (deref ready 5000 :timeout)))
            (interaction/enqueue! app "a command" :command (constantly nil))
            (is (empty? @told))
            (interaction/dequeue! app)
            (.clear (.getQueue ^ThreadPoolExecutor (:runner app)))
            (when-not correction-first?
              (interaction/pause! app true)
              (is (empty? @told)))
            (interaction/enqueue! app "Read only instead" :steer #(deliver result :ran-separately))
            (when correction-first?
              (is (empty? @told))
              (interaction/pause! app true))
            (is (= [[:withdraw :redirect]] @told))
            (deliver go true)
            (is (= "Read only instead" (deref result 5000 :timeout))))
          (finally (deliver go true) (interaction/close! app)))))))

(deftest stopping-during-the-closing-summary-leaves-the-client-usable
  (with-open [ui (interface)]
    (let [app (interaction/begin ui {})
          summary (promise) after (promise)]
      (try
        (with-redefs [views/turn-summary (fn [& _] (deliver summary true) (Thread/sleep 5000) "late")]
          (interaction/enqueue! app "work" :command #(swap! (:activity ui) assoc :cells 1))
          (is (= true (deref summary 5000 :timeout)))
          (interaction/end-turn! app)
          (interaction/enqueue! app "next" :command #(deliver after :ran))
          (is (= :ran (deref after 2000 :timeout))))
        (finally (interaction/close! app))))))

(deftest taking-back-a-follow-up-removes-only-that-message-and-never-runs-it
  (with-open [ui (interface)]
    (let [{:keys [^ThreadPoolExecutor runner] :as app} (interaction/begin ui {})
          ready (promise) go (promise) ran (atom [])]
      (try
        (interaction/enqueue! app "first" :steer #(do (deliver ready true) @go))
        (is (true? (deref ready 4000 false)))
        (interaction/enqueue! app "later" :follow-up #(swap! ran conj :message))
        (interaction/enqueue! app "model" :command #(swap! ran conj :command))
        (is (= "(queue \"later\")" (interaction/dequeue! app)))
        (is (nil? (interaction/dequeue! app)))
        (deliver go true)
        (.shutdown runner)
        (is (.awaitTermination runner 5 TimeUnit/SECONDS))
        (is (= [:command] @ran))
        (finally (deliver go true) (interaction/close! app))))))

(deftest a-typed-form-runs-beside-a-turn-and-can-stop-it-without-stopping-itself
  (with-open [ui (interface)]
    (let [app (interaction/begin ui {})
          started (promise) stopped (promise) go (promise) after (promise)]
      (try
        (interaction/enqueue! app "long turn" :steer
                              #(try (deliver started true) @go (catch InterruptedException e (deliver stopped true) (throw e))))
        (is (true? (deref started 5000 :timeout)))
        (is (true? (deref (interaction/form! app (fn [] (interaction/end-turn! app) (Thread/sleep 1) (deliver after :finished))) 5000 :timeout)))
        (is (true? (deref stopped 5000 :timeout)))
        (is (= :finished (deref after 0 :interrupted)))
        (let [form (promise) ended (interaction/form! app #(do (deliver form true) (Thread/sleep 60000)))]
          (is (true? (deref form 5000 :timeout)))
          (interaction/end-turn! app)
          (is (true? (deref ended 5000 :timeout)) "Esc also ends a form")
          ;; The form answers just before its activity ends.
          (is (await! #(nil? @(:activity ui)))))
        (finally (deliver go true) (interaction/close! app))))))

(deftest a-command-stopped-before-the-worker-starts-cannot-change-the-saved-session
  (let [root (.toFile (Files/createTempDirectory "cancel" (make-array FileAttribute 0)))
        settings {:workspace (doto (io/file root "repo") .mkdir) :state-dir (io/file root "sessions")
                  :model "original" :effort "low" :save? true}
        gate (promise)]
    (try
      (with-open [ui (interface)]
        (let [app (interaction/begin ui settings)
              ^ThreadPoolExecutor runner (:runner app)
              s (session/open-session settings)]
          (try
            (history/save! (:store s) (swap! (:state s) assoc :pending "Review pricing" :interrupted? true))
            ;; The first job has left the queue, but the thread hasn't started it.
            (.setThreadFactory runner (reify ThreadFactory
                                        (newThread [_ runnable]
                                          (.unstarted (Thread/ofVirtual) #(do @gate (.run ^Runnable runnable))))))
            (interaction/enqueue! app "change effort" :command #(session/set-effort! s "high"))
            (interaction/enqueue! app "queued" :command #(session/set-effort! s "medium"))
            (interaction/end-turn! app)
            (deliver gate true)
            (interaction/enqueue! app "next" :command #(session/set-model! s "new"))
            (.shutdown runner)
            (is (.awaitTermination runner 5 TimeUnit/SECONDS))
            (finally (deliver gate true) (interaction/close! app) ((:close! s))))
          (with-open [reopened (history/open-session settings (:id s))]
            (is (= "low" (get-in reopened [:snapshot :effort])))
            (is (= "new" (get-in reopened [:snapshot :model]))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest work-beside-a-turn-ends-with-it-only-when-the-person-stops-everything
  (with-open [ui (interface)]
    (let [app (interaction/begin ui {})
          started (promise) stopped (promise)]
      (try
        (interaction/beside! app #(try (deliver started true) (Thread/sleep 60000)
                                       (catch InterruptedException e (deliver stopped true) (throw e))))
        (is (true? (deref started 5000 :timeout)))
        (is (true? (deref (interaction/form! app (constantly nil)) 5000 :timeout)))
        (is (not (realized? stopped)))
        (interaction/end-turn! app)
        (is (true? (deref stopped 5000 :timeout)))
        (finally (interaction/close! app))))))
