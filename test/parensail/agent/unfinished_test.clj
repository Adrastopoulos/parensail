(ns parensail.agent.unfinished-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.jobs :as jobs]
            [parensail.agent.unfinished :as unfinished]
            [parensail.session.history :as history]
            [parensail.session.ledger :as ledger])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-crash-does-not-hide-what-ran-and-nothing-runs-again-by-itself
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "unfinished" (make-array FileAttribute 0))))
        settings {:workspace (doto (io/file root "work") .mkdir) :state-dir (io/file root "state")}]
    (try
      (with-open [store (history/open-session settings nil)]
        (let [disk (ledger/open store)
              told (atom [])
              process (fn [] (let [table (jobs/open (constantly nil))] [table (unfinished/open disk table #(swap! told conj (:text %)))]))
              run! (fn [table id label] (jobs/add! table {:id id :kind :command :label label}))
              [table left] (process)]
          (doseq [[id label] {"push" "git push" "test" "make test" "old" "make old" "gone" "sleep 9"}] (run! table id label))
          (jobs/add! table {:id "helper" :kind :agent :label "Has an entry of its own"})
          (jobs/end! table "test" {:state :failed :exit 2 :out "2 tests failed"})
          (jobs/end! table "gone" {:state :stopped} true)
          (testing "what the model has heard is old only when the conversation is saved"
            (jobs/end! table "old" {:state :finished :exit 0})
            (is (str/includes? (jobs/news! table) "make old"))
            (is (= #{"push" "test" "old"} (set (keys (ledger/entries disk :jobs)))))
            (unfinished/heard! left)
            (is (= #{"push"} (set (keys (ledger/entries disk :jobs))))))
          (jobs/add! table {:id "late" :kind :command :label "make late"})
          (jobs/end! table "late" {:state :failed :exit 3 :out "late failure"})
          (testing "the next process tells both, once"
            (let [[table left] (process)
                  news (jobs/news! table)]
              (is (re-find #"command push \(git push\) was running when Parensail ended.*Check what it did before you repeat it" news))
              (is (re-find #"(?s)make late.*exit 3.*late failure" news))
              (is (zero? (jobs/running table)))
              (unfinished/heard! left)
              (is (= 1 (count @told)) "The person reads what was cut off.")
              (is (nil? (jobs/news! (first (process)))))))
          (testing "and what did not react when the person left"
            (unfinished/cut! disk [{:id "deaf" :kind :command :label "make deaf"} {:id "helper" :kind :agent :label "Goes its own way"}])
            (is (re-find #"command deaf \(make deaf\) did not react.*Check what it did" (jobs/news! (first (process)))))
            (is (re-find #"make deaf" (peek @told))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
