(ns parensail.improve-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.history :as history]
            [parensail.live :as live]
            [parensail.provider.http :as http]
            [parensail.session :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration]))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "invocation" :function
                                              {:name "repl" :arguments (json/write-str {:title "Try the change" :code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- with-client [responses f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "reviewed" (make-array FileAttribute 0))))
        settings {:save? true :dev true :model "m" :state-dir (io/file root "sessions")
                  :workspace (str (doto (io/file root "checkout") .mkdir)) :guidance-dir (io/file root "rules")
                  :commands true :event! identity :interactive? true
                  :approve (fn [_] (throw (AssertionError. "Restricted agent requested a grant")))}]
    (try
      (http/with-provider :openai-chat responses
        (fn [connection requests]
          (let [s (session/open-session (assoc settings :connection connection))]
            (try (f s requests settings)
                 (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(def ^:private proposal
  (cell "(self/propose! 'live/initials \"(defn initials [s] (apply str (map first (str/split s #\\\" +\\\"))))\" [{:args [\"Ada Lovelace\"] :expect \"AL\"}])"))

(deftest an-independent-example-and-a-working-proposal-are-both-required-before-activation
  (with-client [(cell "(self/doc self/propose!)") proposal (answer "Private proposal explanation.")
                (cell "(self/accept! [{:args [\"Grace  Hopper\"] :expect \"GH\"}])") (answer "Reviewed.")
                (answer "Goal achieved.")]
    (fn [s requests settings]
      (session/improve! s 3 "Make the command" (Duration/ofMinutes 1) true)
      (let [bodies (mapv :body @requests)
            review (nth bodies 3)]
        (is (= 6 (count bodies)))
        (is (str/includes? (:content (peek (:messages (second bodies)))) ":kind \"REPL function\""))
        (is (not (str/includes? (pr-str review) "Private proposal explanation.")))
        (is (not (re-find #"host/run|self/persist!|self/redefine!|self/propose!" (pr-str (:tools review)))))
        (is (= "KT" (live/call! (:live s) "live/initials" ["Katherine Tate"])))
        (let [new-image (live/open settings #{})]
          (try (is (= "TS" (live/call! new-image "live/initials" ["Tim Smith"])))
               (is (= 2 (:passed (live/verify! new-image))))
               (finally (live/close! new-image))))
        (let [snapshot (history/read-snapshot settings (:id s))]
          (is (str/includes? (:content (peek (:messages snapshot))) "live/initials"))
          (is (not (str/includes? (pr-str snapshot) "Private proposal explanation."))))))))

(deftest a-reviewers-counterexample-cannot-replace-the-working-image
  (with-client [proposal (answer "Authored.")
                (cell "(self/accept! [{:args [\"one\"] :expect 3}])")
                (cell "(self/accept! [{:args [\"one two\"] :expect \"OT\"}])") (answer "Reviewed.")
                (answer "I have no better proposal.")]
    (fn [s requests settings]
      (session/improve! s 3 "Uppercase initials" (Duration/ofMinutes 1) true)
      (let [bodies (mapv :body @requests)]
        (is (= 6 (count bodies)))
        (is (str/includes? (:content (peek (:messages (nth bodies 3)))) "Provide 1–24 examples"))
        (is (str/includes? (:content (peek (:messages (peek bodies)))) "example 2 failed")))
      (is (empty? (live/commands (:live s))))
      (is (not (.exists (io/file (history/storage-directory settings) "live.json")))))))

(deftest approval-in-prose-or-an-echo-of-the-authors-example-does-not-pass
  (with-client [proposal (answer "Authored.")
                (cell "(self/accept! [{:args [\"Ada Lovelace\"] :expect \"AL\"}])") (answer "APPROVE")]
    (fn [s requests _]
      (session/improve! s 1 "Produce initials" (Duration/ofMinutes 1) false)
      (is (= 4 (count @requests)))
      (is (empty? (live/commands (:live s))))
      (is (str/includes? (:content (peek (:messages @(:state s)))) "Rejected")))))
