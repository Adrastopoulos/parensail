(ns parensail.agent.watch-test
  "A watch of a pull request in a process that dies. gh is a script that answers
  with a file, so the test decides what GitHub says."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.jobs :as jobs]
            [parensail.provider :as provider]
            [parensail.provider.http :as http]
            [parensail.session.core :as session]
            [parensail.session.ledger :as ledger]
            [parensail.workspace.host :as host]
            [parensail.workspace.pull :as pull])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]))

(def ^:private opened {:headRefOid "abc123" :state "OPEN" :baseRefName "main" :url "https://example.org/pr"})

(defn- eventually [f]
  (loop [tries 1500] (or (f) (when (pos? tries) (Thread/sleep 20) (recur (dec tries))))))

(defn- answer! [root pull]
  (let [new (io/file root "answer.new")]
    (spit new (if (string? pull) pull (json/write-str {:data {:rateLimit {:remaining 5000} :repository {:pullRequest pull}}})))
    (.renameTo new (io/file root "answer"))))

(defn- options [root]
  {:workspace (str (io/file root "work")) :state-dir (str (io/file root "state")) :save? true :commands true :full true :background? true :interactive? true
   :model "m" :context-windows {"m" 1000000}})

(defn -main
  "The process that a test kills: a chat that starts a watch and then waits."
  [root options-file]
  (let [settings (edn/read-string (slurp options-file))
        s (session/open-session (-> settings (update :connection provider/connect) (assoc :event! identity)))]
    (session/prompt! s "Watch it")
    (spit (io/file root "id") (:id s))
    @(promise)))

(defn- reply [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "1" :function {:name "repl" :arguments (json/write-str {:code code})}}]} :finish_reason "tool_calls"}]} "[DONE]"))

(deftest a-watch-goes-on-after-kill-9-and-tells-the-merge-once
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "watch" (make-array FileAttribute 0))))
        gh (io/file root "bin" "gh")]
    (try
      (.mkdir (io/file root "work"))
      (io/make-parents gh)
      (spit gh (str "#!/bin/sh\necho asked >> " root "/calls\nexec cat " root "/answer\n"))
      (.setExecutable gh true)
      (answer! root opened)
      (http/with-provider :openai-chat
        [(cell "(job/watch-pr \"a/b\" 1)") (reply "Watching.") (reply "Merged.") (reply "Nothing new.")]
        (fn [connection requests]
          (let [settings (assoc (options root) :connection connection)
                file (doto (io/file root "options.edn")
                       (spit (pr-str (assoc settings :connection {:protocol :openai-chat :api-key "k" :retry-waits [] :base-url (:base-url connection)}))))
                start! (fn []
                         (let [builder (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java") "-cp" (System/getProperty "java.class.path")
                                                                         "clojure.main" "-m" "parensail.agent.watch-test" (str root) (str file)])]
                           (.put (.environment builder) "PATH" (str (.getParent gh) ":" (System/getenv "PATH")))
                           (.redirectErrorStream builder true)
                           (.redirectOutput builder (io/file root "log"))
                           (.start builder)))
                process (start!)]
            (try
              (is (eventually #(and (.exists (io/file root "id")) (.exists (io/file root "calls")))) (slurp (io/file root "log")))
              ;; This is SIGKILL: no shutdown hook and no finally runs.
              (.destroyForcibly process)
              (is (.waitFor process 20 TimeUnit/SECONDS))
              (is (= 137 (.exitValue process)))
              (answer! root (assoc opened :state "MERGED" :mergedAt "2026-01-01T00:00:00Z" :mergeCommit {:oid "feed"}))
              (let [woken (promise)
                    resume (fn [] (session/open-session (assoc settings :resume (slurp (io/file root "id"))
                                                               :event! #(when (and (= :job-ready (:type %)) (:wake? %)) (deliver woken %)))))
                    execute host/execute]
                ;; This process keeps its own search path.
                (with-redefs [host/execute
                              (fn [^ProcessBuilder builder & more]
                                (when (= "gh" (first (.command builder))) (.command builder ^java.util.List (into [(str gh)] (rest (.command builder)))))
                                (apply execute builder more))]
                  (let [s (resume)]
                    (try
                      (is (some? (deref woken 20000 nil)))
                      (session/wake! s)
                      (is (str/includes? (str (get-in @requests [2 :body :messages])) "a/b#1 merged at 2026-01-01T00:00:00Z as feed"))
                      (is (= {} (ledger/entries (:ledger s) :jobs)))
                      (finally ((:close! s)))))
                  (testing "a later start has nothing to tell"
                    (let [s (resume)]
                      (try (is (= [] (jobs/listing (:background s))))
                           (is (false? (jobs/news? (:background s))))
                           (finally ((:close! s))))))))
              (finally (.destroyForcibly process))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-watch-outlives-an-orderly-end-but-not-a-stop
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "watch" (make-array FileAttribute 0))))
        asked (atom 0)]
    (.mkdir (io/file root "work"))
    (try
      (http/with-provider :openai-chat [(reply "Hello.")]
        (fn [connection _]
          (with-redefs [pull/watch! (fn [& _] (swap! asked inc) @(promise))]
            (let [settings (assoc (options root) :connection connection :event! identity)
                  s (session/open-session settings)]
              (session/prompt! s "Hello")
              (session/evaluate! s "(job/watch-pr \"a/b\" 1)")
              ((:close! s))
              (let [again (session/open-session (assoc settings :resume (:id s)))
                    [{:keys [id state label]} :as all] (jobs/listing (:background again))]
                (is (= [1 :running "Watch a/b#1"] [(count all) state label]))
                (is (eventually #(= 2 @asked)))
                (jobs/stop! (:background again) id)
                ((:close! again)))
              (let [last-one (session/open-session (assoc settings :resume (:id s)))]
                (is (= [] (jobs/listing (:background last-one))))
                ((:close! last-one)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-failed-call-is-no-end-of-a-watch-and-no-merge
  (let [answers (atom [(ex-info "gh api failed (exit 1)." {:transient true}) {:pull opened :failures []}
                       (ex-info "Could not resolve host" {}) (ex-info "gh api failed (exit 1)." {:transient true}) (ex-info "Bad gateway" {})
                       {:pull (assoc opened :state "MERGED") :failures []}
                       {:pull (assoc opened :state "MERGED" :mergedAt "2026-01-01T00:00:00Z") :failures []}])
        progress (atom [])
        ask (fn [& _] (let [[before] (swap-vals! answers subvec 1) answer (first before)] (if (instance? Exception answer) (throw answer) answer)))
        watch #(pull/watch! "." (merge (pull/target "a/b" 1) %) {:progress! (partial swap! progress conj) :warn! identity})]
    (with-redefs [parensail.workspace.pull/snapshot ask
                  parensail.workspace.pull/pause! (constantly nil)]
      (is (= :merged (:outcome (watch nil))))
      (is (= [] @answers))
      (is (some #(str/includes? % "Could not resolve host") @progress))
      (testing "but a pull request that never answered is a mistake"
        (reset! answers [(ex-info "No such pull request" {})])
        (is (thrown-with-msg? Exception #"No such pull request" (watch nil)))))))
