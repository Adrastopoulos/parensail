(ns parensail.workspace.pull-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.workspace.pull :as pull]))

(def ^:private opened {:headRefOid "abc123" :state "OPEN" :baseRefName "main" :url "https://example.org/pr"})
(def ^:private start {:since 1000})

(defn- observe [state fields]
  (pull/assess "a/b#1" state {:pull (merge opened fields)} 20000))

(deftest a-watch-ends-on-merge-close-or-failed-required-checks-of-the-current-head
  (let [failed {:failures ["build: https://example.org/run"]}
        assess #(pull/assess "a/b#1" start (assoc failed :pull (assoc opened :state %1 :mergedAt %2)) 5000)]
    (is (= :merged (:outcome (assess "MERGED" "2026-01-01T00:00:00Z"))))
    (is (nil? (:outcome (assess "MERGED" nil))))
    (is (= :closed (:outcome (assess "CLOSED" nil))))
    (is (= :checks-failed (:outcome (assess "OPEN" nil))))
    (is (str/includes? (:out (assess "OPEN" nil)) "https://example.org/run"))
    (is (nil? (:outcome (observe start {}))))))

(deftest a-queue-removal-must-persist-and-not-be-part-of-an-automatic-repair
  (let [queued (observe start {:isInMergeQueue true})
        once-out (observe queued {})
        pending {:labels {:nodes [{:name "auto-merge-on-update"}]}}
        conflict {:timelineItems {:nodes [{:createdAt "1970-01-01T00:00:05Z" :reason "merge_conflict"}]}}
        dropped {:mergeable "CONFLICTING" :labels {:nodes [{:name "queue-dropped"}]}}]
    (is (nil? (:outcome once-out)))
    (is (= :left-queue (:outcome (observe once-out {}))))
    (doseq [transient [pending {:isInMergeQueue true} {:autoMergeRequest {}}]]
      (is (nil? (:outcome (observe (observe once-out transient) {})))))
    (is (nil? (:outcome (observe once-out conflict))))
    (is (= :left-queue (:outcome (pull/assess "a/b#1" once-out {:pull (merge opened conflict)} 610000))))
    (is (nil? (:outcome (observe start (assoc dropped :isDraft true)))))
    (is (= :conflict (:outcome (observe start dropped))))))

(deftest the-watcher-checks-every-page-without-blaming-a-superseded-commit
  (let [page (fn [sha checks more?]
               {:pull (assoc opened :commits {:nodes [{:commit {:oid sha :statusCheckRollup
                                                                {:contexts {:nodes checks :pageInfo {:hasNextPage more? :endCursor "next"}}}}}]})})
        first-page (page "abc123" [{:conclusion "FAILURE" :isRequired false} {:isRequired true :state "PENDING"}] true)
        scan (fn [sha]
               (with-redefs [parensail.workspace.pull/page (fn [_ _ after]
                                                             (if after (page sha [{:context "compile" :state "ERROR" :isRequired true}] false) first-page))]
                 (#'pull/snapshot "." (pull/target "a/b" 1))))]
    (is (= ["compile: https://example.org/pr"] (:failures (scan "abc123"))))
    (is (nil? (:failures (scan "old"))))))

(deftest watch-targets-are-not-commands-or-graphql-fragments
  (is (= "a/b#42" (:ref (pull/target "a/b" 42))))
  (doseq [[repo n] [["org" 1] ["a/b; echo" 1] ["a/b\"}" 1] ["a/b" -1] ["a/b" "-F"]]]
    (is (thrown? Exception (pull/target repo n)))))
