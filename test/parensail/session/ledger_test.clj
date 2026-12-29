(ns parensail.session.ledger-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]
            [parensail.session.ledger :as ledger])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(deftest accepted-work-outlives-the-process-and-goes-only-with-its-chat
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "ledger" (make-array FileAttribute 0))))
        settings {:workspace (doto (io/file root "work") .mkdir) :state-dir (io/file root "state")}
        open #(history/open-session settings %)]
    (try
      (let [store (open nil)
            kept (ledger/open store)]
        (history/save! store {:model "m" :messages [] :pending "Work"})
        (ledger/put! kept :agents "a1" {:state :running :task "λ \"x\"\n"})
        (ledger/put! kept :agents "a1" {:state :asking :task "λ \"x\"\n"})
        (ledger/put! kept :tasks "t1" {:n 1})
        (ledger/remove! kept :tasks "t1")
        (is (thrown? clojure.lang.ExceptionInfo (ledger/put! kept :tasks "../out" {})))
        ;; What a crash in the middle of a save leaves.
        (spit (io/file (:dir kept) "agents" ".new-1.tmp") "{:sta")
        (.close store)
        (with-open [again (open (:id store))]
          (is (= {"a1" {:state :asking :task "λ \"x\"\n"}} (ledger/entries (ledger/open again) :agents)))
          (is (= {} (ledger/entries (ledger/open again) :tasks)))
          (is (= "rwx------" (PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath (io/file (:dir kept))) (make-array java.nio.file.LinkOption 0)))))))
      (let [unsaved (open nil)]
        (ledger/put! (ledger/open unsaved) :agents "a1" {})
        (.close unsaved)
        (is (not (.exists (history/ledger-directory unsaved)))))
      (is (nil? (ledger/remove! nil :agents "a1")))
      (is (= {} (ledger/entries nil :agents)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
