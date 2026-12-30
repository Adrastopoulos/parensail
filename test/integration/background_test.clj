(ns integration.background-test
  "What runs beside a turn. Files are the gates, so no test depends on how fast
  the computer is: a cell ends only after the test lets it."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.jobs :as jobs]
            [support.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- cells [& calls]
  (http/sse {:choices [{:delta {:tool_calls (map-indexed (fn [i arguments]
                                                           {:index i :id (str (random-uuid))
                                                            :function {:name "repl" :arguments (json/write-str (merge {:final false :wait nil} arguments))}})
                                                         calls)}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- reply [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- with-session [options responders f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "background" (make-array FileAttribute 0))))
        dir (doto (io/file root "work") .mkdir)
        woken (java.util.concurrent.LinkedBlockingQueue.)]
    (try
      (http/with-provider :openai-chat responders
        (fn [connection requests]
          (let [s (session/open-session (merge {:workspace (str dir) :connection connection :model "m" :context-windows {"m" 1000000} :background? true :interactive? true
                                                :event! #(when (and (= :job-ready (:type %)) (:wake? %)) (.put woken (:id %)))} options))]
            (try (f {:s s :dir dir :requests requests :open! #(spit (io/file dir %) "")
                     :woken! #(.poll woken 20 java.util.concurrent.TimeUnit/SECONDS)})
                 (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- until [gate] (str "(while (not (.exists (io/file " (pr-str gate) "))) (Thread/sleep 10))"))

(defn- sent
  "The last message of a request."
  [requests n]
  (:content (peek (get-in @requests [n :body :messages]))))

(defn- eventually [f]
  (loop [tries 1000] (or (f) (when (pos? tries) (Thread/sleep 20) (recur (dec tries))))))

(deftest a-long-cell-goes-on-beside-other-cells-and-reports-its-end-once
  (with-session {}
    [(cells {:title "Slow sum" :wait 250 :code (str "(def base 40) (println \"started\") " (until "go") " (def total (+ base 2)) :summed")})
     ;; The first cell can go to the background before it has run anything.
     (cells {:wait 30000 :code "(while (not (resolve 'base)) (Thread/sleep 10)) (inc (deref (resolve 'base)))"})
     (reply "Waiting.") (reply "The sum is there.")
     (cells {:code "total"}) (reply "42")]
    (fn [{:keys [s requests open! woken!]}]
      (session/prompt! s "Add")
      (is (re-find #"Still running as \w{8}" (sent requests 1)))
      (is (= "41" (sent requests 2)))
      (let [[{:keys [id state]}] (jobs/listing (:background s))]
        (is (= :running state))
        (is (eventually #(= "started\n" (:out (jobs/result (:background s) id nil true))))))
      (open! "go")
      (is (some? (woken!)))
      (session/wake! s)
      (session/wake! s)
      (is (= 4 (count @requests)) "the second wake-up has nothing to tell")
      (is (re-find #"Slow sum\) finished" (sent requests 3)))
      (is (str/includes? (sent requests 3) ":summed"))
      (session/prompt! s "How much?")
      (is (= "42" (sent requests 5))))))

(deftest overlapping-cells-keep-their-own-end-hooks-until-the-work-finishes
  (let [events (atom [])
        observe (fn [{:keys [cell]}]
                  (swap! events conj [:start cell])
                  (fn [outcome] (swap! events conj [outcome cell])))]
    (with-session {:hooks {:on-cell observe}}
      [(cells {:wait 250 :code (until "go")}) (cells {:code "(sh! \"exit 2\")" :wait 30000}) (reply "Waiting.")]
      (fn [{:keys [s open! woken!]}]
        (session/prompt! s "Run both.")
        (let [[[_ slow] [_ quick]] @events]
          (is (not= slow quick))
          (is (= [[:start slow] [:start quick] [:failed quick]] @events))
          (open! "go")
          (is (some? (woken!)))
          (is (= [:succeeded slow] (last @events))))))))

(deftest where-nobody-can-stop-a-cell-one-without-a-sign-of-work-ends-and-the-turn-goes-on
  (with-session {:background? false}
    [(cells {:code "(do (println \"before\") (Thread/sleep 600000))"})
     (cells {:code "(sh \"sleep 600\")"})
     (cells {:code "(do (dotimes [i 8] (println i) (Thread/sleep 1000)) :counted)"})
     (reply "Done.")]
    (fn [{:keys [s requests]}]
      ;; The start of the REPL must not use up the limit.
      (session/evaluate! s "1")
      (with-redefs [session/quiet-ms 5000]
        (session/prompt! s "Work")
        (is (re-find #"(?s)^Stopped: this cell showed no sign of work.*before" (sent requests 1)))
        (is (re-find #"^Stopped: " (sent requests 2)))
        (is (re-find #"(?s)7\n:counted" (sent requests 3)) "Output is a sign of work.")
        (is (= "Done." (:content (peek (:messages @(:state s))))))))))

(deftest a-step-whose-command-failed-is-not-shown-as-done
  (let [events (atom [])]
    (with-session {:event! #(swap! events conj %)}
      [(cells {:title "Run ls command" :code "(sh \"ls /does-not-exist\")"}) (reply "There is no such folder.")]
      (fn [{:keys [s]}]
        (session/prompt! s "Run the shell command: ls /does-not-exist")
        (let [{:keys [failed]} (first (filter #(= :result (:type %)) @events))]
          (is (pos? (:exit failed)))
          (is (str/includes? (:cause failed) "does-not-exist")))))))

(deftest a-step-says-that-it-runs-until-its-end-says-how-it-went
  (let [events (atom [])]
    (with-session {:event! #(swap! events conj %)}
      [(cells {:title "Run make check" :wait 250 :code "(let [r (sh \"until [ -e go ]; do sleep 0.05; done; echo tests; echo broken >&2; exit 2\")] (println (:out r)))"})
       (reply "Waiting.") (reply "It failed.")]
      (fn [{:keys [s open!]}]
        (session/prompt! s "Check")
        (let [{:keys [running failed]} (first (filter #(= :result (:type %)) @events))]
          (is (= running (:id (first (jobs/listing (:background s))))))
          (is (nil? failed))
          (is (not-any? #(contains? % :failed) (:messages @(:state s))) "a resumed chat does not show it as done")
          (open! "go")
          (is (eventually #(some (comp #{:job-ready} :type) @events)))
          (is (= {:label "Run make check" :state :failed :exit 2 :cause "broken"}
                 (dissoc (:ended (first (filter #(= :job-ready (:type %)) @events))) :nanos))))))))

(deftest an-end-during-a-turn-reaches-the-model-with-the-next-result
  (with-session {}
    [(cells {:wait 250 :code (str (until "go") " (println \"from the background\")")})
     (cells {:code (str "(spit \"go\" \"\") " (until "heard"))})
     (cells {:code "1"})
     (reply "Done.")]
    (fn [{:keys [s requests open! woken!]}]
      (let [turn (future (session/prompt! s "Work"))]
        (is (some? (woken!)))
        (open! "heard")
        (deref turn 20000 nil)
        (is (str/includes? (sent requests 2) "from the background"))
        (session/wake! s)
        (is (= 4 (count @requests)))))))

(deftest one-request-waits-for-a-job-and-gets-its-result
  (with-session {}
    [(cells {:code "(def j (:id (job/start \"until [ -e go ]; do sleep 0.05; done; echo built\")))"})
     (cells {:wait 600000 :code "(job/wait j)"})
     (reply "Built.")]
    (fn [{:keys [s requests open!]}]
      (let [turn (future (session/prompt! s "Build"))]
        (is (eventually #(= 2 (count @requests))))
        (Thread/sleep 500)
        (is (not (realized? turn)))
        (open! "go")
        (is (not= :late (deref turn 20000 :late)))
        (is (= [{:out "built\n" :state "finished" :exit 0}] (map #(select-keys % [:out :state :exit]) (edn/read-string (sent requests 2)))))
        (session/wake! s)
        (is (= 3 (count @requests)) "Its end is no news any more.")))))

(deftest a-long-wait-ends-when-something-else-needs-the-chat
  (with-session {}
    [(cells {:code "(job/start \"until [ -e go ]; do sleep 0.05; done; exit 3\")"})
     (cells {:wait 600000 :code (until "never")})
     (reply "I look at the failure.")]
    (fn [{:keys [s requests open!]}]
      (let [turn (future (session/prompt! s "Work"))]
        (is (eventually #(= 2 (count @requests))))
        (open! "go")
        (is (not= :late (deref turn 20000 :late)))
        (is (str/includes? (sent requests 2) "Still running"))
        (is (str/includes? (sent requests 2) "failed, exit 3"))))))

(deftest a-question-that-nobody-answers-holds-neither-the-turn-nor-the-next-one
  (let [asked (promise) allow (promise)]
    (with-session {:commands true :approve (fn [_] (deliver asked true) @allow)}
      [(cells {:wait 5000 :code "(:exit (host/run \"true\"))"})
       (reply "I go on when you allow it.") (reply "Read the message.") (reply "It ran.")]
      (fn [{:keys [s requests woken!]}]
        ;; The start of the REPL must not use up the wait.
        (session/evaluate! s "1")
        (with-redefs [session/question-ms 500]
          (session/prompt! s "Run it")
          (is (true? (deref asked 0 false)))
          (is (re-find #"Still running as \w{8}.*It waits for the user" (sent requests 1)))
          (session/prompt! s "A message")
          (is (= "Read the message." (:content (peek (:messages @(:state s))))))
          (deliver allow true)
          (is (some? (woken!)))
          (session/wake! s)
          (is (re-find #"0" (str (peek (get-in @requests [3 :body :messages])))) "The answer still counts."))))))

(deftest a-message-of-the-person-does-not-wait-for-the-cell-that-runs
  (let [message (atom nil)]
    (with-session {:steer! #(first (reset-vals! message nil))}
      [(cells {:wait 30000 :code (str "(spit \"started\" \"\") " (until "go") " (spit \"finished\" \"\") :all-done")})
       (reply "Heard you.")
       (reply "And the cell is done.")]
      (fn [{:keys [s dir requests open! woken!]}]
        (let [turn (future (session/prompt! s "Work"))]
          (is (eventually #(.exists (io/file dir "started"))))
          (reset! message "How is it going?")
          (jobs/press! (:background s) true)
          (is (not= :late (deref turn 20000 :late)) "the cell cannot have ended")
          (is (= "How is it going?" (sent requests 1)))
          (is (not (.exists (io/file dir "finished"))))
          (jobs/press! (:background s) false)
          (open! "go")
          (is (some? (woken!)))
          (is (.exists (io/file dir "finished")))
          (session/wake! s)
          (is (str/includes? (sent requests 2) ":all-done")))))))

(deftest a-stopped-or-failed-turn-ends-its-cell-but-nothing-in-the-background
  (with-session {}
    [(cells {:code (str "(job/start \"while [ ! -e go ]; do sleep 0.05; done; echo job-output\")")}
            {:wait 250 :code (str (until "go") " :cell-done")}
            {:wait 30000 :code (str "(spit \"started\" \"\") " (until "never") " (spit \"survived\" \"\")")})
     (http/respond 400 {} "{\"error\":{\"message\":\"no\"}}")
     (reply "Both are done.")]
    (fn [{:keys [s dir requests open! woken!]}]
      (let [outcome (promise)
            turn (Thread/startVirtualThread #(deliver outcome (try (session/prompt! s "Work") (catch InterruptedException _ :stopped))))]
        (is (eventually #(.exists (io/file dir "started"))))
        (.interrupt turn)
        (is (= :stopped (deref outcome 20000 :late))))
      (is (thrown? Exception (session/prompt! s "Fail")))
      (is (= [:running :running] (map :state (jobs/listing (:background s)))))
      (open! "go")
      (is (every? some? [(woken!) (woken!)]))
      (session/wake! s)
      (is (every? #(str/includes? (sent requests 2) %) ["job-output" ":cell-done"]))
      (is (not (.exists (io/file dir "survived")))))))

(deftest stopping-everything-ends-cells-and-commands-in-the-background
  (with-session {}
    [(cells {:code "(job/start \"sleep 600\")"} {:wait 250 :code (until "never")}) (reply "Waiting.")]
    (fn [{:keys [s]}]
      (session/prompt! s "Work")
      ((:cancel-work! s))
      (is (= [:stopped :stopped] (map :state (jobs/listing (:background s)))))
      (is (false? (jobs/news? (:background s))))
      (is (= "3" (session/evaluate! s "(+ 1 2)"))))))

(deftest a-long-failing-command-shows-its-end-and-keeps-the-rest-in-pages
  (with-session {:commands true :full true}
    [(cells {:code "(sh! \"seq 100000; echo THE CAUSE; exit 3\")"})
     (cells {:code "(host/run \"seq 100000 >&2; echo out; exit 4\")"})
     (reply "Seen.")]
    (fn [{:keys [s requests]}]
      (session/prompt! s "Test")
      (doseq [[n cause exit] [[1 "THE CAUSE" "3"] [2 "99999\\n100000\\n" "4"]]
              :let [text (sent requests n)]]
        (is (< (count text) 20000))
        (is (str/includes? text cause))
        (is (str/includes? text exit)))
      (is (str/includes? (sent requests 2) ":out \"out\\n\""))
      (let [[_ id] (re-find #"job/result \"(\w+)\"" (sent requests 1))
            pages (->> (jobs/result (:background s) id 0 false)
                       (iterate #(when (:next %) (jobs/result (:background s) id (:next %) false)))
                       (take-while some?))]
        (is (str/includes? (str/join (map :out pages)) "\n49999\n50000\n50001\n"))))))

(deftest reads-of-one-answer-run-together-and-writes-keep-their-order
  (let [events (atom [])
        meet (fn [mine other] {:reads true :wait 30000 :title mine
                               :code (str "(spit " (pr-str mine) " \"\") " (until other) " " (pr-str mine))})]
    (with-session {:event! #(swap! events conj (select-keys % [:type :id :cell]))}
      ;; Each of the first two ends only if the other one has started.
      [(cells {:code "(spit \"order\" \"1\" :append true)"}
              (meet "a" "b") (meet "b" "a")
              {:code "(spit \"order\" \"2\" :append true)"} {:code "(slurp \"order\")"})
       (reply "Done.")]
      (fn [{:keys [s requests]}]
        (is (not= :late (deref (future (session/prompt! s "Compare")) 30000 :late)))
        (is (= ["\"a\"" "\"b\"" "nil" "\"12\""]
               (mapv :content (take-last 4 (get-in @requests [1 :body :messages])))))
        (let [shown (map :id (filter #(= :cell (:type %)) @events))]
          (is (= 5 (count (distinct shown)) (count (filter #(= :result (:type %)) @events))))
          (is (every? (set shown) (keep :cell @events))))
        (is (nil? (:phase @(:meter s))) "the clocks of calls that overlap have all stopped")))))

(deftest a-message-sent-now-cuts-off-the-reply-and-both-stay-in-the-chat
  (let [message (atom nil)
        written (promise)
        never (promise)]
    (with-session {:steer! #(first (reset-vals! message nil))
                   :event! #(when (= :delta (:type %)) (deliver written true))}
      [(fn [exchange]
         (http/start! exchange 200 0 {"Content-Type" "text/event-stream"})
         (http/write! exchange (http/frame {:choices [{:delta {:content "I will delete"}}]}))
         (deref never 20000 nil))
       (reply "Not deleting.")]
      (fn [{:keys [s requests]}]
        (let [turn (future (session/prompt! s "Tidy up"))]
          (is (true? (deref written 20000 false)))
          (reset! message "Delete nothing")
          (session/cut-reply! s)
          (is (not= :late (deref turn 15000 :late)))
          (deliver never true)
          (is (= [["user" "Tidy up"] ["assistant" "I will delete"] ["user" "Delete nothing"]]
                 (mapv (juxt :role :content) (rest (get-in @requests [1 :body :messages])))))
          (session/cut-reply! s)
          (is (= "Not deleting." (:content (peek (:messages @(:state s)))))))))))
