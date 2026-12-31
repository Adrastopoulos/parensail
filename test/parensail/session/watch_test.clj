(ns parensail.session.watch-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.jobs :as jobs]
            [parensail.hooks :as hooks]
            [parensail.repl.host :as repl]
            [parensail.session.activity :as activity]
            [parensail.session.core :as session]
            [parensail.session.watch :as watch]
            [support.http :as http])
  (:import [java.io Closeable]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-chat
  "Calls f with a session and its tracker, which hears every event of the session."
  [settings f]
  (let [workspace (.toFile (Files/createTempDirectory "watch" (make-array FileAttribute 0)))
        tracker (atom nil)
        s (session/open-session (merge {:workspace workspace :model "m" :interactive? true
                                        :event! #(some-> @tracker (watch/changed! %))}
                                       settings))]
    (try
      (reset! tracker (watch/open s))
      (f s @tracker)
      (finally (watch/close! @tracker) ((:close! s)) (run! io/delete-file (reverse (file-seq workspace)))))))

(defn- follow
  "Reads the views as a client does, until one is as wanted. Returns all of them."
  [tracker wanted?]
  (loop [views [(watch/view tracker nil nil)]]
    (let [{:keys [generation cursor] :as now} (peek views)]
      (cond (nil? now) (throw (ex-info "The wanted view did not come." {:views views}))
            (wanted? now) views
            :else (recur (conj views (watch/view tracker generation cursor)))))))

(defn- said [view] (mapv (juxt :id :role :text) (:messages view)))

(defn- text [& parts] (map (fn [part] {:choices [{:delta {:content part}}]}) parts))

(deftest a-reply-shows-while-it-is-written-and-keeps-its-place-when-saved
  (let [more (promise)]
    (http/with-provider :openai-chat
      [(fn [exchange]
         (http/start! exchange 200 0 {"Content-Type" "text/event-stream"})
         (run! #(http/write! exchange (http/frame %)) (cons {:choices [{:delta {:reasoning_content "hidden thought"}}]} (text "Hel")))
         @more
         (run! #(http/write! exchange (http/frame %))
               [{:choices [{:delta {:content "lo"} :finish_reason "stop"}]} {:choices [] :usage {:prompt_tokens 7 :completion_tokens 2}} "[DONE]"]))]
      (fn [connection _]
        (with-chat {:connection connection}
          (fn [s tracker]
            (let [turn (future (session/prompt! s "Hi"))
                  before (follow tracker #(= 2 (count (:messages %))))
                  after (do (deliver more true) (follow tracker #(and (= "idle" (:state %)) (= 2 (count (:messages %))) (= "Hello" (:text (peek (:messages %)))))))
                  views (into before after)]
              @turn
              (is (= [["m0" "user" "Hi"] ["m1" "assistant" "Hel"]] (said (peek before))))
              (is (= "Writing" (:running (peek before))))
              (let [end (watch/view tracker nil nil)]
                (is (= [["m0" "user" "Hi"] ["m1" "assistant" "Hello"]] (said end)))
                (is (= {:input 7 :output 2 :context 7} (:meter end)))
                (is (= ["Hi" "m" nil] ((juxt :title :model :running) end))))
              (is (apply <= (map :cursor views)))
              (is (every? #(>= 2 (count (:messages %))) views) "no view has the reply twice")
              (is (not (str/includes? (pr-str views) "hidden thought"))))))))))

(deftest a-cell-shows-as-activity-until-it-has-a-result
  (let [more (promise)]
    ;; Only the process of the REPL is not real.
    (with-redefs [repl/start (fn [& _] (reify Closeable (close [_])))
                  repl/evaluate (fn [& _] @more "42")]
      (http/with-provider :openai-chat
        [(http/sse {:choices [{:delta {:content "Checking."
                                       :tool_calls [{:index 0 :id "a" :function {:name "repl" :arguments (json/write-str {:code "(+ 40 2)" :title "Add numbers"})}}]}
                               :finish_reason "tool_calls"}]} "[DONE]")
         (http/sse {:choices [{:delta {:content "It is 42."} :finish_reason "stop"}]} "[DONE]")]
        (fn [connection _]
          (with-chat {:connection connection}
            (fn [s tracker]
              (let [turn (future (session/prompt! s "Add"))
                    before (follow tracker #(and (seq (:activity %)) (= "Add numbers" (:running %))))
                    after (do (deliver more true) (follow tracker #(and (= "idle" (:state %)) (= "It is 42." (:text (peek (:messages %)))))))
                    views (into before after)]
                @turn
                (is (= [["m0" "user" "Add"] ["m1" "assistant" "Checking."]] (said (peek before))))
                (is (= [["Add numbers" "running"]] (map (juxt :label :state) (:activity (peek before)))))
                (is (= [["m0" "user" "Add"] ["m1" "assistant" "Checking."] ["m2" "tool" "42"] ["m3" "assistant" "It is 42."]]
                       (said (peek after))))
                (is (empty? (:activity (peek after))))
                (is (not-any? #(re-find #"Interrupted|\(\+ 40 2\)" (pr-str %)) views))
                (is (every? #(apply distinct? (map :id (:messages %))) (filter (comp seq :messages) views)))))))))))

(deftest a-reply-that-starts-again-replaces-its-beginning
  (with-chat {}
    (fn [{:keys [state meter]} tracker]
      (let [reply #(:text (peek (:messages (watch/view tracker nil nil))))
            say! #(watch/changed! tracker {:type :delta :text %})]
        (swap! state assoc :pending "Hi" :running-effort "default")
        (say! "First")
        (is (= "First" (reply)))
        (watch/changed! tracker {:type :retry :text "Trying again"})
        (say! "Second")
        (is (= "Second" (reply)))
        (swap! meter assoc :running [:provider])
        (say! "Third")
        (is (= "Third" (reply)))
        (swap! state #(-> % (dissoc :running-effort) (assoc :pending nil :messages [{:role "user" :content "Hi"} {:role "assistant" :content "Third"}])))
        ;; A computed answer comes after its save.
        (say! "Third")
        (is (= ["Hi" "Third"] (mapv :text (:messages (watch/view tracker nil nil)))))))))

(deftest a-view-has-only-public-text
  (with-chat {}
    (fn [{:keys [state background]} tracker]
      (let [call {:id "c1" :type "function" :function {:name "repl" :arguments "{\"code\":\"SECRET\"}"}}
            messages [{:role "user" :content "Look" :context "SECRET" :file-preview "SECRET"}
                      (with-meta {:role "assistant" :content "" :tool_calls [call]} {:native "SECRET"})
                      {:role "tool" :tool_call_id "c1" :content "Interrupted. Inspect the workspace." :skipped? true}]]
        (swap! state assoc :running-effort "default" :messages messages)
        (watch/changed! tracker {:type :cell :id "cell" :title "Run tests" :code "SECRET"})
        (watch/changed! tracker {:type :command :args ["SECRET"]})
        (watch/changed! tracker {:type :notice :text "Open SECRET" :address "SECRET"})
        (watch/changed! tracker {:type :notice :text "Job started"})
        (jobs/add! background {:id "job" :kind :command :label "curl SECRET"})
        (let [now (watch/view tracker nil nil)]
          (is (= [["m0" "user" "Look"] ["n0" "notice" "Job started"]] (said now)) "a cell that runs has no result yet")
          (is (= [{:id "cell" :label "Run tests" :state "running"} {:id "job" :label "Command" :state "running"}] (:activity now)))
          (is (= 1 (:jobs now)))
          (is (= {} (:meter now)))
          (is (not (str/includes? (json/write-str now) "SECRET"))))
        (jobs/add! background {:id "later" :kind :cell :label "Run tests"})
        (watch/changed! tracker {:type :result :id "cell" :text "SECRET" :running "later"})
        (swap! state #(-> % (dissoc :running-effort) (assoc-in [:messages 2] {:role "tool" :tool_call_id "c1" :content "boom" :failed {:exit 1}})))
        (let [now (watch/view tracker nil nil)]
          (is (= {:id "m2" :role "tool" :text "boom" :failed true} (some #(when (= "m2" (:id %)) %) (:messages now))))
          (is (= #{"Run tests" "Command"} (set (map :label (:activity now)))))
          (is (not (str/includes? (json/write-str now) "SECRET"))))
        (swap! state assoc :messages [{:role "user" :content "Background notification, not a new instruction. Go on."}])
        (is (= "notice" (:role (first (:messages (watch/view tracker nil nil))))) "the app's prompt is not the person's")))))

(deftest a-long-chat-is-cut-with-a-notice
  (with-chat {}
    (fn [{:keys [state]} tracker]
      (let [long-text (apply str (repeat 50000 "x"))]
        (swap! state assoc :messages (vec (repeat 1000 {:role "assistant" :content long-text})))
        (let [{:keys [messages]} (watch/view tracker nil nil)]
          (is (= ["earlier" "notice"] ((juxt :id :role) (first messages))))
          (is (= "m999" (:id (peek messages))))
          (is (str/includes? (:text (peek messages)) "[Cut here."))
          (is (< (reduce + (map (comp count :text) messages)) 210000)))
        ;; The reply that is written has the same end as the saved one.
        (swap! state assoc :messages [] :running-effort "default")
        (run! #(watch/changed! tracker {:type :delta :text %}) (repeat 100 (subs long-text 0 500)))
        (let [live (:messages (watch/view tracker nil nil))]
          (swap! state assoc :messages [{:role "assistant" :content long-text}])
          (is (= live (:messages (watch/view tracker nil nil)))))))))

(deftest a-reader-waits-only-when-it-is-up-to-date
  (with-chat {}
    (fn [{:keys [state background]} tracker]
      (let [{:keys [generation cursor] :as now} (watch/view tracker nil nil)
            next-view #(future (try (watch/view tracker generation cursor) (catch Exception e e)))]
        (is (= cursor (:cursor (watch/view tracker (str (random-uuid)) cursor))) "another owner's cursor does not count")
        (is (= cursor (:cursor (watch/view tracker generation (dec cursor)))))
        (with-redefs-fn {#'watch/wait-ms 50}
          (fn []
            (watch/changed! tracker {:type :usage})
            (is (nil? (watch/view tracker generation cursor)) "an event that shows nothing new is no change")))
        (let [waiting (next-view)]
          (swap! state assoc :name "New name")
          (is (= ["New name" (inc cursor)] ((juxt :title :cursor) (deref waiting 10000 nil)))))
        (let [{:keys [cursor]} (watch/view tracker nil nil)
              ended (promise)
              reader (Thread/startVirtualThread #(deliver ended (try (watch/view tracker generation cursor) (catch InterruptedException _ :interrupted))))]
          (.interrupt reader)
          (is (= :interrupted (deref ended 10000 nil))))
        (let [{:keys [cursor]} (watch/view tracker nil nil)
              waiting (future (try (watch/view tracker generation cursor) (catch Exception e e)))]
          (watch/close! tracker)
          (is (:closed (ex-data (deref waiting 10000 nil)))))
        (is (not (jobs/closed? background)) "the session goes on")
        (is (empty? (filter vector? (keys (.getWatches ^clojure.lang.IRef state)))))
        (is (= [(:id now) false] ((juxt :id :attachable) (watch/summary tracker))))))))

(deftest a-reader-hears-that-the-session-closed
  (with-chat {}
    (fn [s tracker]
      (let [{:keys [generation cursor]} (watch/view tracker nil nil)
            waiting (future (try (watch/view tracker generation cursor) (catch Exception e e)))]
        ((:close! s))
        (is (:closed (ex-data (deref waiting 10000 nil))))))))

(deftest a-question-shows-until-it-is-answered
  (let [answer (promise) screen (atom nil)]
    (with-chat {:asked #(deref screen) :approve (fn [action] (reset! screen {:id "q" :action action}) @answer)}
      (fn [{:keys [authorize!]} tracker]
        (let [asking (future (authorize! {:GET "https://example.com/"}))]
          ;; The terminal tells that the request is on the screen.
          (add-watch screen ::shown (fn [& _] (watch/changed! tracker {:type :question})))
          (watch/changed! tracker {:type :question})
          (let [{:keys [question state running workspace]} (peek (follow tracker :question))]
            (is (= ["asks" "Waiting for your answer"] [state running]))
            (is (= ["q" workspace] ((juxt :id :folder) question)))
            (is (str/includes? (:text question) "https://example.com/")))
          (deliver answer true)
          (is (true? (deref asking 10000 nil)))
          (is (nil? (:question (peek (follow tracker #(= "idle" (:state %))))))))))))

(deftest operators-can-read-scoped-activity-without-granting-the-agent-a-function
  (let [seen (atom [])
        rows (fn [label] (fn [context]
                           (swap! seen conj context)
                           [{:id "1" :label label :state "Waiting" :private "excluded"}]))]
    (with-chat {:hooks (hooks/compose {:activity (rows "First")} {:activity (rows "Second")})}
      (fn [{:keys [id hooks-run]} tracker]
        (is (empty? (hooks/functions hooks-run)))
        (is (empty? @seen))
        (let [result (watch/view tracker nil nil)]
          (is (= [{:session id} {:session id}] @seen))
          (is (= ["First" "Second"] (mapv :label (:activity result))))
          (is (= 2 (count (set (map :id (:activity result))))))
          (is (not (str/includes? (pr-str result) "excluded")))
          (is (not (contains? (watch/summary tracker) :activity))))))))

(deftest the-cost-is-unknown-unless-every-request-has-a-price
  (with-chat {:model-window {"m" 1000}}
    (fn [{:keys [meter]} tracker]
      (let [seen #(:meter (watch/view tracker nil nil))]
        (swap! meter assoc :input 10 :output 2 :cost 1500000 :priced 1 :reports 1 :requests 1)
        (is (= {:input 10 :output 2 :limit 1000 :dollars 1.5} (seen)))
        (activity/during meter :provider #(is (= 1.5 (:dollars (seen))) "a request that runs hides nothing"))
        (is (not (contains? (seen) :dollars)) "it ended without a report")
        (swap! meter assoc :reports 2)
        (is (not (contains? (seen) :dollars)) "its report had no price")
        (swap! meter assoc :priced 2 :helpers {:requests 1 :reports 1 :input 5 :cost 500000 :priced 1})
        (is (= {:input 10 :output 2 :limit 1000 :dollars 2.0} (seen)) "helpers are a part of the cost of the chat")
        (swap! meter assoc-in [:helpers :requests] 2)
        (is (not (contains? (seen) :dollars)) "a helper reported nothing")))))
