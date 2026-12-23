(ns parensail.interaction-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.interaction :as interaction]
            [parensail.session :as session])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ThreadFactory ThreadPoolExecutor TimeUnit]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(deftest a-command-stopped-before-the-worker-starts-cannot-change-the-saved-session
  (let [root (.toFile (Files/createTempDirectory "cancel" (make-array FileAttribute 0)))
        settings {:workspace (doto (io/file root "repo") .mkdir) :state-dir (io/file root "sessions")
                  :model "original" :effort "low" :save? true}
        gate (promise)]
    (try
      (with-open [term (LineDisciplineTerminal. "test" "xterm" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
        (let [ui {:terminal term :input (editor/create term (constantly []) identity identity)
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
            (interaction/enqueue! app "change effort" false #(session/set-effort! s "high"))
            (interaction/enqueue! app "queued" false #(session/set-effort! s "medium"))
            (interaction/stop! app)
            (deliver gate true)
            (interaction/enqueue! app "next" false #(session/set-model! s "new"))
            (.shutdown runner)
            (is (.awaitTermination runner 5 TimeUnit/SECONDS))
            (finally (deliver gate true) (interaction/close! app) ((:close! s))))
          (with-open [reopened (history/open-session settings (:id s))]
            (is (= "low" (get-in reopened [:snapshot :effort])))
            (is (= "new" (get-in reopened [:snapshot :model]))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
