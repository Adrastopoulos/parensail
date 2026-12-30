(ns parensail.hooks-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.jobs :as jobs]
            [parensail.config :as config]
            [parensail.agent.goal :as goal]
            [parensail.hooks :as hooks]
            [support.http :as http]
            [parensail.image :as image]
            [parensail.release :as release]
            [parensail.server :as server]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- cells [& codes]
  (http/sse {:choices [{:delta {:tool_calls (map-indexed (fn [n code]
                                                           {:index n :id (str "c" n)
                                                            :function {:name "repl" :arguments (json/write-str {:code code :reads true})}})
                                                         codes)}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- with-directory [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "hooks" (make-array FileAttribute 0))))]
    (try (f root (doto (io/file root "work") .mkdir))
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-hooks
  "Runs f with a session that has hooks, the requests, and the notices for the person."
  ([hooks responders f] (with-hooks hooks responders {} f))
  ([hooks responders options f]
   (with-directory
     (fn [root workspace]
       (http/with-provider :openai-chat responders
         (fn [connection requests]
           (let [notices (atom [])
                 s (session/open-session (merge {:connection connection :workspace (str workspace) :state-dir (str (io/file root "state")) :model "m"
                                                 :agents true :interactive? true :approve (constantly true) :hooks hooks
                                                 :event! #(when (= :notice (:type %)) (swap! notices conj (:text %)))}
                                                options))]
             (try (f s requests notices)
                  (finally ((:close! s)))))))))))

(defn- results
  "What the model got for each cell of the last round."
  [requests]
  (mapv :content (take-while #(= "tool" (:role %)) (rseq (vec (:messages (:body (last @requests))))))))

(defn- eventually [f]
  (loop [n 500] (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))

(deftest a-refusal-stops-one-call-and-not-its-neighbours
  (with-hooks {:before-call (fn [{:keys [function args]}]
                              (cond (= ["project/search" ["secret"]] [function args]) "Use the index in docs instead."
                                    (and (= "repl" function) (str/includes? (first args) "drop-all")) "Ask the user first."))}
    [(cells "(+ 40 2)" "(project/search \"secret\")" "(spit \"drop-all\" 1)" "(count (:matches (project/search \"x\")))") (answer "Done")]
    (fn [s requests _]
      (session/prompt! s "Look")
      (let [[found file search sum] (results requests)]
        (is (= ["0" "42"] [found sum]))
        (is (str/includes? search "Not run. Use the index in docs instead."))
        (is (= "Not run. Ask the user first." file)))
      (is (= "Done" (:content (peek (:messages @(:state s))))))
      (testing "what the person types is theirs"
        (is (str/includes? (binding [session/*lane* "person"] (session/evaluate! s "(project/search \"secret\")")) ":matches"))))))

(deftest a-guard-that-fails-or-hangs-stays-shut
  (doseq [[guard cause] [[(fn [_] (throw (Exception. "private detail"))) "private detail"]
                         [(fn [_] (Thread/sleep 60000)) "did not end"]]]
    (with-redefs [hooks/limit-ms 300]
      (with-hooks {:before-call guard}
        [(cells "(spit \"a\" 1)" "(spit \"b\" 1)") (answer "Stopped")]
        (fn [s requests notices]
          (session/prompt! s "Write")
          (is (every? #(str/includes? % "The user's hook that checks calls failed") (results requests)))
          (is (not-any? #(str/includes? % "private") (results requests)))
          (is (empty? (.list (io/file (get-in s [:settings :workspace])))))
          (is (= 1 (count (filter #(str/includes? % cause) @notices))) "The person hears of it once."))))))

(deftest a-check-sees-the-start-the-cells-and-the-calls-of-a-helper
  (let [seen (atom #{})]
    (with-hooks {:before-call (fn [{:keys [function agent? args]}]
                                (swap! seen conj [function agent?])
                                (when (and agent? (= ["project/search" ["secret"]] [function args])) "Not for helpers."))}
      [(cells "(agent/await (agent/spawn {:task \"Look.\"}))") (cells "(project/search \"secret\")") (answer "Nothing found.") (answer "Done")]
      (fn [s requests _]
        (session/prompt! s "Delegate")
        (is (= #{["repl" false] ["agent/spawn" false] ["agent/await" false] ["repl" true] ["project/search" true]} @seen))
        (is (str/includes? (:content (last (:messages (:body (nth @requests 2))))) "Not run. Not for helpers."))))))

(deftest a-cell-observer-sees-only-approved-model-work-and-its-outcome
  (let [events (atom [])
        on-cell (fn [{:keys [workspace session model effort cell agent-id agent-session]}]
                  (let [file (io/file workspace "made")
                        saved #(when (.exists file) (slurp file))]
                    (swap! events conj [:start cell (saved) session model effort agent-id agent-session])
                    (fn [outcome] (swap! events conj [outcome cell (saved)]))))
        hooks {:on-cell on-cell :before-call #(when (= ["blocked"] (:args %)) "Not allowed.")}]
    (with-hooks hooks [(cells "blocked" "(spit \"made\" \"one\")") (cells "(sh! \"exit 2\")") (answer "Done.")]
      {:effort "high"}
      (fn [s _ _]
        (binding [session/*lane* "person"] (session/evaluate! s "(spit \"made\" \"typed\")"))
        (session/prompt! s "Work")
        (let [[[_ first-id] _ [_ second-id]] @events]
          (is (and first-id second-id (not= first-id second-id)))
          (is (= [[:start first-id "typed" (:id s) "m" "high" nil nil] [:succeeded first-id "one"]
                  [:start second-id "one" (:id s) "m" "high" nil nil] [:failed second-id "one"]] @events)))))
    (reset! events [])
    (with-hooks hooks [(cells "(+ 1 2)") (answer "Done.")] {:read-only? true}
      (fn [s requests _]
        (session/prompt! s "Read")
        (is (= ["3"] (results requests)))
        (is (empty? @events))))))

(deftest a-broken-or-late-observer-cannot-stop-the-cell-or-lose-the-answer
  (let [first? (atom true) never (promise)]
    (with-redefs [hooks/limit-ms 300]
      (with-hooks {:on-cell (fn [_]
                              (when (first (reset-vals! first? false)) (throw (Exception. "observer error")))
                              (fn [_] @never))}
        [(cells "(def x 40)") (cells "(inc x)") (cells "(+ x 2)") (answer "Done.")]
        (fn [s requests notices]
          (session/prompt! s "Work")
          (is (= ["42"] (results requests)))
          (is (= 2 (count (filter #(str/includes? % "on-cell") @notices))) "Each problem reaches the person once."))))))

(deftest a-stop-does-not-wait-for-the-observer-to-finish
  (let [working (promise) finished (promise) release (promise)]
    (with-hooks {:on-cell (fn [_] (fn [outcome] (deliver finished outcome) @release))
                 :functions {"gate/wait" {:usage "(gate/wait) waits" :invoke (fn [_] (deliver working true) @release)}}}
      [(cells "(gate/wait)")]
      (fn [s _ _]
        (let [ended (promise)
              turn (Thread/startVirtualThread #(deliver ended (try (session/prompt! s "Wait") (catch InterruptedException _ :stopped))))]
          (try
            (is (deref working 10000 false))
            (.interrupt turn)
            (is (= :stopped (deref finished 5000 nil)))
            (is (= :stopped (deref ended 5000 nil)))
            (finally (deliver release true))))))))

(deftest hooks-beside-the-chat-can-tell-the-model-and-end-with-it
  (let [ended (promise)
        hooks {:beside (fn [{:keys [tell! notice!]}]
                         (tell! "The disk is full.")
                         (notice! "Checked the disk.")
                         (try (while true (Thread/sleep 50)) (finally (deliver ended true))))}]
    (with-hooks hooks [(answer "Noted")]
      (fn [s requests notices]
        (is (eventually #(jobs/news? (:background s))))
        (session/wake! s)
        (is (str/includes? (:content (last (:messages (:body (first @requests))))) "From a hook of the user: The disk is full."))
        (is (eventually #(some #{"Checked the disk."} @notices)))
        (is (= ["beside"] (:hooks s)))
        (is (not (realized? ended)))))
    (is (deref ended 5000 false)))
  (with-hooks {:beside (fn [_] (throw (Exception. "disk broke")))} []
    (fn [s _ notices]
      (is (eventually #(some (fn [text] (str/includes? text "disk broke")) @notices)))
      (is (= "42" (session/evaluate! s "(+ 40 2)"))))))

(deftest messages-reach-a-slow-hook-in-order-while-the-chat-goes-on
  (let [heard (atom [])
        go (promise)
        hook (fn [{:keys [role content note! saved?]}]
               (when (= "user" role) (deref go 5000 nil) (note! "The ledger team owns rounding."))
               (Thread/sleep 100)
               (swap! heard conj [role content saved?]))]
    (with-hooks {:on-message hook} [(fn [exchange] (deliver go true) (Thread/sleep 500) ((cells "(+ 40 2)") exchange)) (answer "They do.")]
      (fn [s requests _]
        (session/prompt! s "Who decides?")
        (let [[prompt result] (map #(:content (last (:messages (:body %)))) @requests)]
          (is (not (str/includes? prompt "ledger team")))
          (is (str/starts-with? result "42"))
          (is (str/includes? result "From a hook of the user: The ledger team owns rounding.")))))
    (is (= [["user" "Who decides?" false] ["assistant" "They do." false]] @heard) "The end of the chat waits for the last one.")))

(defn- waited
  "What the hook has got after some time in which it could get more."
  [calls n]
  (eventually #(<= n (count @calls)))
  (Thread/sleep 600)
  (mapv (juxt :reason :text) @calls))

(deftest a-person-who-is-away-hears-once-that-the-chat-waits
  (let [calls (atom []) allow (promise)
        hook {:on-waiting #(swap! calls conj %)}
        options {:background? true :commands true}]
    (with-redefs [hooks/patience-ms 300]
      (testing "after a turn"
        (with-hooks hook [(answer "It is 42.")] options
          (fn [s _ _]
            (session/prompt! s "What is it?")
            (is (= [["done" "It is 42."]] (waited calls 1)))
            (is (= (:id s) (:session (first @calls)))))))
      (testing "with an open question, but not when the answer comes at once"
        (reset! calls [])
        (with-hooks hook [(cells "(host/run \"true\")") (answer "Done.")] (assoc options :approve (fn [_] @allow))
          (fn [s _ _]
            (let [turn (future (session/prompt! s "Run it"))]
              (is (= [["question" "Run on host: true"]] (mapv #(update % 1 (comp first str/split-lines)) (waited calls 1))))
              (deliver allow true)
              @turn)))
        (reset! calls [])
        (with-hooks hook [(cells "(host/run \"true\")") (answer "Done.")] options
          (fn [s _ _]
            (session/prompt! s "Run it")
            (is (= [["done" "Done."]] (waited calls 1))))))
      (testing "not while a job still runs, whose end starts a turn"
        (reset! calls [])
        (with-hooks hook [(cells "(job/start \"sleep 30\")") (answer "Waiting.")] options
          (fn [s _ _]
            (session/prompt! s "Start it")
            (is (= [] (waited calls 0))))))
      (testing "after a failure"
        (reset! calls [])
        (with-hooks hook [(http/respond 401 {} "")] options
          (fn [s _ _]
            (is (thrown? Exception (session/prompt! s "Hello")))
            (is (= "failed" (ffirst (waited calls 1))))))))))

(deftest functions-of-the-person-are-in-the-repl-and-a-reload-replaces-them
  (let [offer (fn [value] {:functions {"stock/count" {:usage "(stock/count {:item name}) how many there are" :invoke (fn [_ {:keys [item]}] {:item item :n value})}}})]
    (with-hooks (offer 1) []
      (fn [s _ _]
        (is (= "{:item \"rope\", :n 1}" (session/evaluate! s "(def x 5) (stock/count {:item \"rope\"})")))
        (is (str/includes? (:content (session/evaluate! s "(stock/count)")) "Usage: (stock/count {:item name})"))
        (let [renewed (session/renew! s {:hooks (offer 2)})]
          (is (= "[5 2]" (session/evaluate! renewed "[x (:n (stock/count {:item \"rope\"}))]"))))))))

(deftest a-hooks-file-is-valid-or-says-what-is-wrong
  (with-directory
    (fn [root workspace]
      (let [file (io/file root "mine.clj")
            read! (fn [text] (spit file text) (hooks/read-hooks file))]
        (doseq [[text problem] [["{:before-call" #"does not load"] ["(fn [_])" #"must be a map"] ["{:before-cal identity}" #"Unknown key: :before-cal"]
                                ["{:functions {\"file/x\" {:usage \"\" :invoke identity}}}" #"does not use"]]]
          (is (thrown-with-msg? Exception problem (read! text))))
        (testing "only the configuration can name it, and the sandbox never sees it"
          (spit file "{:before-call (constantly nil)}")
          (spit (io/file root "config.edn") "{:hooks-file \"mine.clj\"}")
          (let [settings (config/read-config (str (io/file root "config.edn")))]
            (is (= ["before-call"] (hooks/listing (:hooks settings))))
            (is (thrown-with-msg? Exception #"private configuration"
                                  (session/open-session (assoc settings :workspace (str root) :event! identity))))
            (let [s (session/open-session {:workspace (str workspace) :event! identity})]
              (try (is (empty? (:hooks s))) (finally ((:close! s)))))))))))

(deftest every-namespace-of-the-repl-is-closed-to-the-functions-of-a-hooks-file
  (with-hooks {} []
    (fn [s _ _]
      (doseq [space (set (map #(first (str/split % #"/")) (filter #(str/includes? % "/") (concat (keys (session/functions s)) (keys (goal/operations nil))))))]
        (is (contains? @#'hooks/taken space) space)))))

(deftest the-example-holds-helpers-while-the-budget-runs-dry
  (with-directory
    (fn [root _]
      (let [answer-file (io/file root "forecast.json")
            command (doto (io/file root "budget-forecast") (spit (str "#!/bin/sh\ncat '" answer-file "'\n")) (.setExecutable true))
            file (io/file root "hooks.clj")
            forecast! #(spit answer-file (json/write-str {:left % :per_hour 10 :hours_to_renewal 24}))]
        (spit file (str/replace (slurp "examples/hooks.clj") "\"budget-forecast\"" (pr-str (str command))))
        (with-hooks (hooks/read-hooks file)
          [(cells "(budget/show)" "(agent/spawn {:task \"Look.\"})") (answer "Alone then")]
          (fn [s requests _]
            (forecast! 120)
            (is (str/includes? (session/evaluate! s "(budget/show)") "on hold"))
            (session/prompt! s "Delegate")
            (is (some #(str/includes? % "Finish the work yourself, without a helper.") (results requests)))
            (forecast! 500)
            (is (str/includes? (session/evaluate! s "(budget/show)") "Helpers are allowed"))))))))

(deftest reload-loads-the-file-again-and-keeps-the-old-hooks-if-it-is-wrong
  (with-directory
    (fn [root _]
      (let [file (doto (io/file root "hooks.clj") (spit "{:functions {\"stock/count\" {:usage \"\" :invoke (fn [_] 1)}}}"))
            release {:build {:revision "a"} :launch [] :files (delay {})}]
        (with-hooks (hooks/read-hooks file) []
          (fn [s _ _]
            (let [current (atom s)
                  server {:current current :settings {:hooks-file file} :peer (atom nil) :unsent (atom []) :offered (atom nil)}
                  reload! #(with-redefs [release/running (constantly release) release/installed (constantly release) image/modified? (constantly false)]
                             (#'server/update! server))
                  value #(session/evaluate! @current "(stock/count)")]
              (is (= "1" (value)))
              (spit file "{:functions {\"stock/count\" {:usage \"\" :invoke (fn [_] 2)}}}")
              (reload!)
              (is (= "2" (value)))
              (spit file "{:functions")
              (is (thrown-with-msg? Exception #"earlier hooks stay active.*does not load" (reload!)))
              (is (= "2" (value))))))))))
