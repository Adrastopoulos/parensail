(ns parensail.agent.jobs-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.image :as image]
            [parensail.agent.jobs :as jobs]
            [support.http :as http]
            [parensail.session.core :as session]
            [parensail.workspace.host :as host])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration]))

(defn- with-room [options f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "jobs" (make-array FileAttribute 0))))
        repo (doto (io/file root "repo") .mkdir)
        ready (promise)
        settings (merge {:workspace (str repo) :background? true :commands true :interactive? true :model "test"
                         :event! #(when (= :job-ready (:type %)) (deliver ready %))} options)]
    (try
      (let [s (session/open-session settings)]
        (try (f s repo ready) (finally ((:close! s)))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "call" :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- reply [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(deftest a-command-outlives-a-reply-and-notifies-the-same-chat-once
  (http/with-provider :openai-chat
    [(cell "(def task (job/start \"read x < gate; echo $x; exit 7\")) task") (reply "Waiting.")
     (cell "(job/result (:id task))") (reply "Exit 7.")]
    (fn [connection requests]
      (with-room {:connection connection}
        (fn [s dir ready]
          (let [gate (io/file dir "gate")
                process (.start (ProcessBuilder. ^java.util.List ["mkfifo" (str gate)]))]
            (is (zero? (.waitFor process)))
            ((:prompt! s) "Run this check.")
            (is (= 2 (count @requests)))
            (is (= :running (:state (first (jobs/listing (:background s))))))
            (with-open [writer (java.io.RandomAccessFile. gate "rw")]
              (.writeBytes writer "Result 714\n")
              (let [{:keys [wake?]} (deref ready 8000 nil)]
                (is (true? wake?))
                (session/wake! s)
                (session/wake! s)
                (is (= 4 (count @requests)))
                (is (= 1 (count (re-seq #"Result 714" (str (get-in @requests [2 :body :messages]))))))
                ;; Output must not count as the person's words, which can authorize a web page.
                (is (not-any? #(str/includes? (:content %) "Result 714") (filter #(= "user" (:role %)) (:messages @(:state s)))))
                (let [output (edn/read-string (:content (peek (get-in @requests [3 :body :messages]))))]
                  (is (= [7 "Result 714\n" "failed"] ((juxt :exit :out :state) output))))))))))))

(deftest a-success-can-wait-for-the-next-turn-but-a-failure-always-wakes
  (let [wakes (atom {})]
    (with-room {:event! #(when (= :job-ready (:type %)) (swap! wakes assoc (:id %) (:wake? %)))}
      (fn [s _ _]
        (let [table (:background s)
              ;; A turn runs while the job starts.
              start! #(do (swap! (:state s) assoc :running-effort "default")
                          (:id (edn/read-string (session/evaluate! s (str "(job/start " (pr-str %) " {:end :know})")))))
              good (start! "echo fine") bad (start! "exit 3")]
          (loop [n 300] (when (and (pos? n) (< (count @wakes) 2)) (Thread/sleep 20) (recur (dec n))))
          (is (= {good false bad true} @wakes))
          (is (= [bad] (jobs/ready table)))
          (let [news (jobs/news! table)]
            (is (and (str/includes? news good) (str/includes? news bad)) "The next turn hears of both.")))))))

(deftest a-job-that-brings-nothing-for-a-long-time-says-so-and-wakes-the-chat
  (let [wakes (atom 0)]
    (with-redefs [jobs/silent-ms 1000]
      (with-room {:event! #(when (and (= :job-ready (:type %)) (:wake? %)) (swap! wakes inc))}
        (fn [s _ _]
          (let [table (:background s)
                start! #(:id (edn/read-string (session/evaluate! s (str "(job/start " (pr-str %) ")"))))
                eventually (fn [f] (loop [n 400] (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))
                busy (start! "while :; do echo works; sleep 0.2; done")
                hangs (start! "echo queued; sleep 600")
                _ (session/evaluate! s "(job/start \"sleep 601\" {:quiet-minutes 5})")
                news (do (is (eventually #(jobs/news? table))) (jobs/news! table))]
            (is (re-find (re-pattern (str "Command " hangs ".*has had no output")) news))
            (is (not (str/includes? news busy)))
            (is (not (str/includes? news "sleep 601")) "It is silent on purpose.")
            (is (pos? @wakes))
            (is (eventually #(jobs/news? table)) "It says so again when that goes on.")
            (jobs/stop! table hangs)
            (Thread/sleep 2500)
            (is (not (jobs/news? table)) "A stopped job says nothing.")))))))

(deftest news-come-in-the-order-in-which-they-happened
  (let [table (jobs/open (constantly nil))
        ids (mapv str (range 12))]
    (doseq [id ids]
      (if (even? (parse-long id))
        (jobs/note! table {:id id :text (str "News " id ".")})
        (do (jobs/add! table {:id id :kind :command :label (str "make " id)})
            (jobs/end! table id {:state :finished :exit 0}))))
    (is (= ids (jobs/ready table)))
    (is (= ids (map #(or (second (re-find #"^News (\d+)" %)) (second (re-find #"\(make (\d+)\)" %))) (str/split (jobs/news! table) #"\n\n"))))
    (is (not (jobs/news? table)))))

(deftest the-operator-can-read-pages-without-triggering-or-consuming-a-turn
  (with-room {}
    (fn [s _ ready]
      (let [id (:id (edn/read-string (session/evaluate! s "(job/start \"printf '%09000d' 4\")")))
            event (deref ready 5000 nil)
            result #(jobs/result (:background s) id % false)
            first-page (result 0)]
        (is (= [id false] ((juxt :id :wake?) event)))
        (is (false? (jobs/news? (:background s))))
        (is (= (str (.repeat "0" 8999) "4") (str (:out first-page) (:out (result (:next first-page))))))
        (is (thrown? Exception (result -1)))
        (is (thrown? Exception (result 10000)))))))

(deftest a-refused-host-job-and-a-stopped-command-never-write
  (with-room {:approve (constantly false)}
    (fn [s dir ready]
      (is (thrown-with-msg? Exception #"declined" (session/evaluate! s "(job/start \"touch private\" {:host true})")))
      (is (empty? (jobs/listing (:background s))))
      (is (not (.exists (io/file dir "private"))))
      (let [cell #(session/evaluate! s %)
            id (:id (edn/read-string (cell "(job/start \"sleep 30; touch late\")")))]
        (is (= :stopped (:state (jobs/stop! (:background s) id))))
        (is (= "stopped" (:state (edn/read-string (cell (str "(job/result " (pr-str id) ")"))))))
        (is (not (realized? ready)))
        (is (not (.exists (io/file dir "late"))))
        (is (= "42" (cell "(+ 40 2)")))))))

(deftest stop-during-approval-invalidates-the-start-but-not-the-next-job
  (let [asked (promise) allow (promise)]
    (with-room {:approve (fn [_] (deliver asked true) @allow)}
      (fn [s dir ready]
        (let [call (future (session/evaluate! s "(job/start \"touch no\" {:host true})"))]
          (try
            (is (= true (deref asked 60000 false)))
            ((:cancel-work! s))
            (deliver allow true)
            (is (:failed (deref call 60000 :timeout)))
            (is (not (.exists (io/file dir "no"))))
            (session/evaluate! s "(job/start \"touch yes\" {:host true})")
            (is (= :job-ready (:type (deref ready 60000 nil))))
            (is (.exists (io/file dir "yes")))
            (finally (deliver allow false))))))))

(deftest a-timed-live-turn-cannot-leave-a-job-or-request-a-host-grant
  (let [live (image/open {:no-history true})]
    (try
      (http/with-provider :openai-chat
        [(cell "(job/start \"touch never\")") (cell "(host/run \"touch never\")") (reply "Not run.")]
        (fn [connection requests]
          (with-room {:image live :connection connection :approve (fn [_] (throw (AssertionError. "Asked the user")))}
            (fn [s dir _]
              (session/prompt! s "Check this" (Duration/ofSeconds 20))
              (let [answers (map :content (filter :tool_call_id (get-in (last @requests) [:body :messages])))]
                (is (str/includes? (first answers) "timed turn"))
                (is (str/includes? (second answers) "unattended")))
              (is (empty? (jobs/listing (:background s))))
              (is (not (.exists (io/file dir "never"))))))))
      (finally (image/close! live)))))

(deftest sessions-that-cannot-deliver-completions-start-no-jobs
  (doseq [options [{:read-only? true} {:background? false}]]
    (with-room options
      (fn [s _ _]
        (is (= ["job/result"] (filterv #(str/starts-with? % "job/") (keys (session/functions s)))))))))

(defn- eventually [f]
  (loop [n 200] (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))

(deftest a-job-that-does-not-react-is-ended-with-its-processes
  (with-redefs [jobs/stop-limit-ms 300]
    (let [events (atom [])
          table (jobs/open #(swap! events conj %))
          go (promise)
          before (set (map #(.pid %) (iterator-seq (.iterator (.children (java.lang.ProcessHandle/current))))))
          sleeping (fn [] (some #(when (and (not (before (.pid %))) (str/ends-with? (.orElse (.command (.info %)) "") "sleep")) %)
                                (iterator-seq (.iterator (.children (java.lang.ProcessHandle/current))))))
          deaf (fn [_]
                 (doto (Thread. ^Runnable (bound-fn [] (try (host/execute (ProcessBuilder. ^java.util.List ["sleep" "300"]) {} nil) (catch Exception _ nil))))
                   (.setDaemon true) .start)
                 (while (not (realized? go)) (try (deref go) (catch InterruptedException _)))
                 {:exit 0})
          {:keys [id]} (jobs/start! {:background table :event! identity} {:label "deaf"} (constantly deaf))]
      (try
        (let [process (eventually sleeping)
              stopped (deref (future (jobs/stop! table id)) 60000 nil)]
          (is (some? process))
          (is (= :stopped (:state stopped)))
          (is (re-find #"did not react" (str (:note stopped))))
          (is (some #(re-find #"did not react" (str (:text %))) @events))
          (is (eventually #(not (.isAlive process)))))
        (finally (deliver go true))))))

(deftest a-form-that-does-not-react-keeps-neither-the-stop-nor-the-end-of-the-chat
  (let [deaf "(do (def kept 1) (while true (try (Thread/sleep 50) (catch InterruptedException _))))"
        state (.getCanonicalFile (.toFile (Files/createTempDirectory "deaf" (make-array FileAttribute 0))))
        events (atom [])
        start! (fn [s] (session/prompt! s "Run it") (is (= 1 (jobs/running (:background s)))))
        cells (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "call" :function {:name "repl" :arguments (json/write-str {:code deaf :wait 250})}}]}
                                    :finish_reason "tool_calls"}]} "[DONE]")]
    (try
      (http/with-provider :openai-chat [cells (reply "Started.") cells (reply "Started.")]
        (fn [connection _]
          (with-room {:connection connection :save? true :state-dir (str state) :event! #(swap! events conj %)}
            (fn [s _ _]
              (start! s)
              (is (not= ::late (deref (future ((:cancel-work! s))) 10000 ::late)))
              (is (= "2" (session/evaluate! s "(+ 1 1)")) "The next form gets a new REPL.")
              (start! s)
              (is (not= ::late (deref (future ((:close! s))) 15000 ::late)))
              (reset! events [])
              (let [again (session/open-session (assoc (:settings s) :resume (:id s)))]
                (try
                  (is (some #(re-find #"did not react when Parensail closed" (str (:text %))) @events))
                  (is (re-find #"Check what it did" (jobs/news! (:background again))))
                  (finally ((:close! again)))))))))
      (finally (run! io/delete-file (reverse (file-seq state)))))))
