(ns parensail.hooks-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.jobs :as jobs]
            [parensail.config :as config]
            [parensail.hooks :as hooks]
            [parensail.provider.http :as http]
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
  [hooks responders f]
  (with-directory
    (fn [root workspace]
      (http/with-provider :openai-chat responders
        (fn [connection requests]
          (let [notices (atom [])
                s (session/open-session {:connection connection :workspace (str workspace) :state-dir (str (io/file root "state")) :model "m"
                                         :agents true :interactive? true :approve (constantly true) :hooks hooks
                                         :event! #(when (= :notice (:type %)) (swap! notices conj (:text %)))})]
            (try (f s requests notices)
                 (finally ((:close! s))))))))))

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
    (with-redefs [hooks/limits {:waiting 300 :beside 1000}]
      (with-hooks {:before-call guard}
        [(cells "(spit \"a\" 1)" "(spit \"b\" 1)") (answer "Stopped")]
        (fn [s requests notices]
          (session/prompt! s "Write")
          (is (every? #(str/includes? % "The user's hook that checks calls failed") (results requests)))
          (is (not-any? #(str/includes? % "private") (results requests)))
          (is (empty? (.list (io/file (get-in s [:settings :workspace])))))
          (is (= 1 (count (filter #(str/includes? % cause) @notices))) "The person hears of it once."))))))

(deftest what-a-hook-adds-stands-beside-the-result-and-its-failure-changes-nothing
  (let [seen (atom [])]
    (with-hooks {:after-call (fn [{:keys [function result error]}]
                               (swap! seen conj [function (or result error)])
                               (when (= "project/search" function) "The index is a day old."))}
      [(cells "(count (:matches (project/search \"x\")))") (cells "(throw (ex-info \"broken\" {}))") (answer "Done")]
      (fn [s requests _]
        (session/prompt! s "Look")
        (let [content (:content (last (:messages (:body (second @requests)))))]
          (is (str/starts-with? content "0"))
          (is (str/includes? content "The index is a day old.")))
        (is (= ["project/search" "repl" "repl"] (map first @seen)))
        (is (str/includes? (second (peek @seen)) "broken")))))
  (with-hooks {:after-call (fn [_] (throw (Exception. "oops")))}
    [(cells "(+ 40 2)") (answer "Done")]
    (fn [s requests notices]
      (session/prompt! s "Add")
      (is (= ["42"] (results requests)))
      (is (= 1 (count (filter #(str/includes? % "oops") @notices)))))))

(deftest a-request-can-be-changed-and-a-wrong-change-is-not-sent
  (doseq [[change expected] [[(fn [{:keys [model body]}] (when (= "m" model) (assoc body :service_tier "fast"))) "fast"]
                             [(fn [_] (throw (Exception. "oops"))) nil]
                             [(fn [_] "text") nil]
                             [(fn [{:keys [body]}] (assoc body :service_tier inc)) nil]]]
    (with-hooks {:before-request change} [(answer "Hello")]
      (fn [s requests notices]
        (session/prompt! s "Hi")
        (is (= [expected "m"] ((juxt :service_tier :model) (:body (first @requests)))))
        (is (= (nil? expected) (boolean (some #(str/includes? % "Requests are unchanged") @notices))))))))

(deftest hooks-see-the-start-the-cells-and-the-requests-of-a-helper
  (let [seen (atom #{})]
    (with-hooks {:before-call (fn [{:keys [function agent? args]}]
                                (swap! seen conj [function agent?])
                                (when (and agent? (= ["project/search" ["secret"]] [function args])) "Not for helpers."))
                 :before-request (fn [{:keys [body]}] (assoc body :service_tier "fast"))}
      [(cells "(agent/await (agent/spawn {:task \"Look.\"}))") (cells "(project/search \"secret\")") (answer "Nothing found.") (answer "Done")]
      (fn [s requests _]
        (session/prompt! s "Delegate")
        (is (= #{["repl" false] ["agent/spawn" false] ["agent/await" false] ["repl" true] ["project/search" true]} @seen))
        (is (str/includes? (:content (last (:messages (:body (nth @requests 2))))) "Not run. Not for helpers."))
        (is (every? #(= "fast" (:service_tier (:body %))) @requests))))))

(deftest hooks-beside-the-chat-can-tell-the-model-and-end-with-it
  (let [ticks (atom 0)
        hooks {:session-start (fn [{:keys [tell! notice!]}] (tell! "The disk is full.") (notice! "Checked the disk."))
               :timers {"tick" {:every 1 :run (fn [_] (swap! ticks inc) (throw (Exception. "tick broke")))}}}]
    (with-hooks hooks [(answer "Noted")]
      (fn [s requests notices]
        (is (eventually #(jobs/news? (:background s))))
        (session/wake! s)
        (is (str/includes? (:content (last (:messages (:body (first @requests))))) "From a hook of the user: The disk is full."))
        (is (eventually #(and (some #{"Checked the disk."} @notices) (some (fn [text] (str/includes? text "tick broke")) @notices))))
        (is (= ["session-start" "timer tick"] (:hooks s)))))
    (let [after @ticks]
      (Thread/sleep 1500)
      (is (= after @ticks)))))

(deftest functions-of-the-person-are-in-the-repl-and-a-reload-replaces-them
  (let [offer (fn [value] {:functions {"stock/count" {:usage "(stock/count {:item name}) how many there are" :invoke (fn [{:keys [item]}] {:item item :n value})}}})]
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
                                ["{:timers {\"a\" {:every 0 :run identity}}}" #"timer needs"] ["{:functions {\"file/x\" {:usage \"\" :invoke identity}}}" #"does not use"]]]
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
      (doseq [space (set (map #(first (str/split % #"/")) (filter #(str/includes? % "/") (keys (session/functions s)))))]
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
      (let [file (doto (io/file root "hooks.clj") (spit "{:functions {\"stock/count\" {:usage \"\" :invoke (fn [] 1)}}}"))
            release {:build {:revision "a"} :launch [] :files (delay {})}]
        (with-hooks (hooks/read-hooks file) []
          (fn [s _ _]
            (let [current (atom s)
                  server {:current current :settings {:hooks-file file} :peer (atom nil) :unsent (atom []) :offered (atom nil)}
                  reload! #(with-redefs [release/running (constantly release) release/installed (constantly release) image/modified? (constantly false)]
                             (#'server/update! server))
                  value #(session/evaluate! @current "(stock/count)")]
              (is (= "1" (value)))
              (spit file "{:functions {\"stock/count\" {:usage \"\" :invoke (fn [] 2)}}}")
              (reload!)
              (is (= "2" (value)))
              (spit file "{:functions")
              (is (thrown-with-msg? Exception #"earlier hooks stay active.*does not load" (reload!)))
              (is (= "2" (value))))))))))
