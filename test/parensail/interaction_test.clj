(ns parensail.interaction-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.interaction :as interaction]
            [parensail.live :as live]
            [parensail.session :as session])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ThreadFactory ThreadPoolExecutor TimeUnit]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(deftest a-correction-during-consent-never-approves-or-waits-for-the-obsolete-action
  (doseq [before? [true false]]
    (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
      (let [ui {:terminal term :input (editor/create term (constantly []) identity identity nil)
                :prompt (atom "› ") :activity (atom nil)}
            pending (atom nil)
            app (interaction/begin ui pending {})
            ready (promise) asked (promise) go (promise) result (promise)]
        (add-watch pending :approval (fn [_ _ _ request] (when request (deliver asked (:token request)))))
        (try
          (interaction/enqueue! app "original" :steer
                                #(do (deliver ready true) @go
                                     (let [answer (try ((:approve app) {:cell "(spit \"draft\" \"work\")"})
                                                       (catch clojure.lang.ExceptionInfo e
                                                         (when (:redirected (ex-data e)) :redirected)))]
                                       (deliver result [answer ((:steer! app))]))))
          (is (= true (deref ready 5000 :timeout)))
          (when-not before? (deliver go true) (is (string? (deref asked 5000 nil))))
          (interaction/enqueue! app "Read only instead" :steer #(deliver result :ran-separately))
          (deliver go true)
          (is (= [:redirected "Read only instead"] (deref result 5000 :timeout)))
          (is (nil? @pending))
          (is (nil? (interaction/decide! pending (deref asked 1000 nil) true)))
          (finally (deliver go true) (interaction/close! app)))))))

(deftest stopping-during-the-closing-summary-leaves-the-client-usable
  (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
    (let [ui {:terminal term :input (editor/create term (constantly []) identity identity nil)
              :prompt (atom nil) :activity (atom nil)}
          app (interaction/begin ui (atom nil) {})
          summary (promise) after (promise)]
      (try
        (with-redefs [live/render (fn [& _] (deliver summary true) (Thread/sleep 5000) "late")]
          (interaction/enqueue! app "work" :command #(swap! (:activity ui) assoc :cells 1))
          (is (= true (deref summary 5000 :timeout)))
          (interaction/stop! app)
          (interaction/enqueue! app "next" :command #(deliver after :ran))
          (is (= :ran (deref after 2000 :timeout))))
        (finally (interaction/close! app))))))

(deftest a-typed-follow-up-does-not-consent-to-or-interrupt-a-manual-page-open
  (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
    (let [ui {:terminal term :input (editor/create term (constantly []) identity identity nil)
              :prompt (atom nil) :activity (atom nil)}
          pending (atom nil)
          app (interaction/begin ui pending {})
          shown (promise) result (promise) ran (promise)]
      (add-watch pending :test (fn [_ _ _ ask] (when ask (deliver shown (:token ask)))))
      (try
        (interaction/enqueue! app "open" :command
                              #(deliver result ((:approve app) {:operator? true :GET "https://example.org/"})))
        (let [token (deref shown 3000 nil)]
          (is (string? token))
          (interaction/enqueue! app "Compare next" :steer #(deliver ran :done))
          (is (= token (:token @pending)))
          (is (nil? (interaction/decide! pending token :session)))
          (is (true? (interaction/decide! pending token true)))
          (is (true? (deref result 3000 :timeout)))
          (is (= :done (deref ran 3000 :timeout))))
        (finally (interaction/close! app))))))

(deftest taking-back-a-follow-up-removes-only-that-message-and-never-runs-it
  (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
    (let [ui {:terminal term :input (editor/create term (constantly []) identity identity nil)
              :prompt (atom nil) :activity (atom nil)}
          {:keys [^ThreadPoolExecutor runner] :as app} (interaction/begin ui (atom nil) {})
          ready (promise) go (promise) ran (atom [])]
      (try
        (interaction/enqueue! app "first" :steer #(do (deliver ready true) @go))
        (is (true? (deref ready 4000 false)))
        (interaction/enqueue! app "later" :follow-up #(swap! ran conj :message))
        (interaction/enqueue! app "model" :command #(swap! ran conj :command))
        (is (= "/queue later" (interaction/dequeue! app)))
        (is (nil? (interaction/dequeue! app)))
        (deliver go true)
        (.shutdown runner)
        (is (.awaitTermination runner 5 TimeUnit/SECONDS))
        (is (= [:command] @ran))
        (finally (deliver go true) (interaction/close! app))))))

(deftest a-command-stopped-before-the-worker-starts-cannot-change-the-saved-session
  (let [root (.toFile (Files/createTempDirectory "cancel" (make-array FileAttribute 0)))
        settings {:workspace (doto (io/file root "repo") .mkdir) :state-dir (io/file root "sessions")
                  :model "original" :effort "low" :save? true}
        gate (promise)]
    (try
      (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
        (let [ui {:terminal term :input (editor/create term (constantly []) identity identity nil)
                  :prompt (atom "› ") :activity (atom nil)}
              app (interaction/begin ui (atom nil) settings)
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
            (interaction/stop! app)
            (deliver gate true)
            (interaction/enqueue! app "next" :command #(session/set-model! s "new"))
            (.shutdown runner)
            (is (.awaitTermination runner 5 TimeUnit/SECONDS))
            (finally (deliver gate true) (interaction/close! app) ((:close! s))))
          (with-open [reopened (history/open-session settings (:id s))]
            (is (= "low" (get-in reopened [:snapshot :effort])))
            (is (= "new" (get-in reopened [:snapshot :model]))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
