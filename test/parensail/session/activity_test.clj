(ns parensail.session.activity-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.session.activity :as activity]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest time-waiting-for-a-decision-is-not-charged-to-a-running-tool
  (let [meter (atom {})]
    (activity/during meter :tool
                     #(activity/during meter :approval
                                       (fn []
                                         (let [before (activity/snapshot meter)
                                               after (activity/snapshot meter)]
                                           (is (= (:tool before) (:tool after)))
                                           (is (<= (:approval before) (:approval after)))))))
    (let [done (activity/snapshot meter)]
      (is (= 1 (:approvals done) (:cells done)))
      (is (= done (activity/snapshot meter)))
      (is (nil? (:since done))))))

(deftest failed-provider-work-is-accounted-for-without-adding-idle-time-after-reopen
  (let [root (.toFile (Files/createTempDirectory "progress" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)
        settings {:workspace workspace :state-dir (io/file root "sessions") :model "m"
                  :interactive? true :event! identity :save? true}]
    (try
      (http/with-provider :openai-chat [(http/respond 503 {} "")]
        (fn [connection _]
          (let [s (session/open-session (assoc settings :connection connection))]
            (try
              (is (thrown-with-msg? Exception #"503" (session/prompt! s "keep this task")))
              (finally ((:close! s))))
            (let [before (activity/snapshot (:meter s))
                  resumed (session/open-session (assoc settings :connection connection :resume (:id s)))]
              (try
                (is (= 1 (:requests before)))
                (is (pos? (:provider before)))
                (is (= before (activity/snapshot (:meter resumed))))
                (is (= "keep this task" (:pending resumed)))
                (finally ((:close! resumed))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest repeated-usage-frames-count-once-and-an-unreported-request-does-not-inherit-tokens
  (let [root (.toFile (Files/createTempDirectory "tokens" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)
        settings {:workspace workspace :state-dir (io/file root "sessions") :model "m"
                  :interactive? true :event! identity :save? true}
        reply (fn [& usage]
                (apply http/sse (concat [{:choices [{:delta {:content "OK"} :finish_reason "stop"}]}]
                                        (map (fn [report] {:choices [] :usage report}) usage) ["[DONE]"])))
        report {:prompt_tokens 50 :completion_tokens 7 :prompt_tokens_details {:cached_tokens 32}}]
    (try
      (http/with-provider :openai-chat
        [(reply {:completion_tokens 1} report report) (reply) (reply {:prompt_tokens 60 :completion_tokens 4})]
        (fn [connection _]
          (let [opts (assoc settings :connection connection)
                s (session/open-session opts)]
            (try
              (session/prompt! s "First")
              (is (= {:input 50 :output 7 :cache-read 32} (:usage @(:state s))))
              (session/prompt! s "Second")
              (is (nil? (:usage @(:state s))))
              (finally ((:close! s))))
            (let [resumed (session/open-session (assoc opts :resume (:id s)))]
              (try
                (session/prompt! resumed "Third")
                (is (= {:input 60 :output 4} (:usage @(:state resumed))))
                (is (= {:reports 2 :requests 3 :input 110 :output 11 :cache-read 32}
                       (dissoc (activity/snapshot (:meter resumed)) :provider)))
                (finally ((:close! resumed))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest only-the-same-model-resumes-the-last-window-measurement
  (let [root (.toFile (Files/createTempDirectory "last-input" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)
        settings {:workspace workspace :state-dir (io/file root "sessions") :model "measured"
                  :interactive? true :event! identity :save? true}
        reply (http/sse {:choices [{:delta {:content "Done"} :finish_reason "stop"}]
                         :usage {:prompt_tokens 1600 :completion_tokens 240 :private "hidden"}} "[DONE]")]
    (try
      (http/with-provider :openai-chat [reply]
        (fn [connection requests]
          (let [opts (assoc settings :connection connection)
                first-session (session/open-session opts)
                restore (assoc opts :resume (:id first-session))]
            (try (session/prompt! first-session "Inspect") (finally ((:close! first-session))))
            (let [other (session/open-session (assoc restore :model-override "other"))]
              (try (is (nil? (:usage @(:state other)))) (finally ((:close! other)))))
            (let [same (session/open-session restore)]
              (try
                (is (= {:input 1600 :output 240} (:usage @(:state same))))
                (session/set-model! same "different")
                (is (nil? (:usage @(:state same))))
                (is (= 1 (count @requests)))
                (finally ((:close! same))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest activity-checkpoints-retain-only-numeric-totals-not-timestamps-or-secrets
  (let [twelve-hours (* 12 3600 1000000000)
        work {:provider twelve-hours :tool 12000 :requests 1204 :cells 1198}]
    (is (= work (activity/totals (assoc work :approval "invalid" :approvals -1
                                        :phase :tool :since 999999 :key "secret"))))))
