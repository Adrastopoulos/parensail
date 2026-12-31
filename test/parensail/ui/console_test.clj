(ns parensail.ui.console-test
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.client :as client]
            [parensail.ui.console :as console]
            [parensail.ui.interaction :as interaction]
            [support.emulator :refer [await! copied shown with-screen]]
            [parensail.ui.terminal :as terminal]))

(defn- call [id title]
  {:id id :type "function" :function {:name "repl" :arguments (json/write-str (cond-> {:code (str "(secret-" id ")")} title (assoc :title title)))}})

(def ^:private long-answer
  (str (str/join "\n\n" (for [i (range 20)] (str "Paragraph " i ". " (.repeat "word " 20))))
       "\n\nWant me to post that?"))

(deftest a-resumed-chat-shows-its-steps-and-the-whole-last-answer
  (with-screen {:cols 100 :rows 80}
    (fn [{:keys [ui read!] :as app}]
      (#'console/restore-screen! ui [{:role "system" :content "hidden instructions"}
                                     {:role "user" :content "Is this PR relevant?"}
                                     {:role "assistant" :content "" :tool_calls [(call "a" "Read PR") (call "b" "Check state") (call "c" "Never ran") (call "d" nil)]}
                                     {:role "tool" :tool_call_id "a" :content (.repeat "private output " 10) :failed false}
                                     {:role "tool" :tool_call_id "b" :content "private output\nError: Supply an ID." :failed {:cause "Supply an ID."}}
                                     {:role "tool" :tool_call_id "c" :content "Not run. Previous call interrupted." :skipped? true}
                                     {:role "tool" :tool_call_id "d" :content "42" :failed false}
                                     {:role "assistant" :content long-answer}])
      (read! "")
      (let [text (shown app)]
        (is (re-find #"▌ Is this PR relevant\?[\s▌]*\n  ✓ Read PR\n  ✗ Check state  Supply an ID\.\n  – Never ran  Not run\. Previous call interrupted\.\n  ✓ REPL  → 42\n" text))
        (is (str/includes? text "Paragraph 0."))
        (is (str/includes? text "Want me to post that?"))
        (is (not (re-find #"private output|secret-|hidden|\(recall" text)))
        (is (= long-answer @(:reply (:screen ui))) "Alt+C copies the whole answer")))))

(deftest a-notice-does-not-split-the-reply-that-alt-c-copies
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (let [{:keys [event!] :as events} (interaction/events ui false)]
        (event! {:type :delta :text "Run the "})
        (event! {:type :notice :text "Agent a1 · HTTP 529"})
        (read! "")
        (is (str/includes? (shown app) "Agent a1 · HTTP 529"))
        (event! {:type :delta :text "tests."})
        (interaction/finish! events)
        (read! "\033c")
        (is (= ["Run the tests."] (copied app)))))))

(deftest inline-output-separates-an-answer-from-the-steps-but-not-steps-from-each-other
  (let [printed (StringBuilder.)]
    (with-open [term (terminal/virtual 80 24)]
      (let [ui (terminal/open term (constantly []) (constantly nil) (constantly nil)
                              {:inline? true :colors false :paint! (constantly nil) :print! #(.append printed (str % "\n"))})]
        (#'console/restore-screen! ui [{:role "user" :content "Go"}
                                       {:role "assistant" :content "" :tool_calls [(call "a" "One") (call "b" "Two")]}
                                       {:role "tool" :tool_call_id "a" :content "nil" :failed false}
                                       {:role "tool" :tool_call_id "b" :content "nil" :failed false}
                                       {:role "assistant" :content "Done."}])
        (is (= ["▌ Go" "" "  ✓ One" "  ✓ Two" "" "  Done."] (str/split-lines (str printed))))))))

(deftest the-list-of-jobs-tells-what-an-agent-waits-for
  (let [printed (StringBuffer.)
        agent {:model "h" :task "Find the bug" :requests 1}]
    (reset! client/current {:jobs (atom {"a1" (assoc agent :state :running :doing "Trying again in 2s · Overloaded")
                                         "b2" (assoc agent :state :asking :question "Which one?")
                                         "c3" (assoc agent :state :finished)})})
    (try
      (with-redefs [client/call! (constantly [{:id "d4" :kind :command :label "make" :state :failed :exit 2}])]
        (with-open [ui (terminal/open (terminal/virtual 80 24) (constantly []) (constantly nil) (constantly nil)
                                      {:inline? true :colors false :paint! (constantly nil) :print! #(.append printed (str % "\n"))})]
          (let [app (interaction/begin ui {})]
            (try
              (console/submit! app "(jobs)")
              (is (await! #(str/includes? (str printed) "make")))
              (doseq [row ["a1  step 1 · Trying again in 2s · Overloaded" "b2  asks: Which one?" "c3  finished" "d4  failed (exit 2)  make"]]
                (is (str/includes? (str printed) row)))
              (finally (interaction/close! app))))))
      (finally (reset! client/current nil)))))

(deftest a-setting-takes-one-line-and-a-refused-one-says-why
  (let [printed (StringBuffer.)]
    (reset! client/current {:state (atom {:model "m"})})
    (try
      (with-redefs [client/call! (constantly nil)]
        (with-open [ui (terminal/open (terminal/virtual 80 24) (constantly []) (constantly nil) (constantly nil)
                                      {:inline? true :colors false :paint! (constantly nil) :print! #(.append printed (str % "\n"))})]
          (let [app (assoc (interaction/begin ui {}) :bench {:efforts (constantly ["low" "max"])})]
            (try
              (console/submit! app "(effort :max)")
              (is (await! #(str/includes? (str printed) "max")))
              (console/submit! app "(effort :huge)")
              (is (await! #(str/includes? (str printed) "low")))
              (is (= 2 (count (remove str/blank? (str/split-lines (str printed))))))
              (finally (interaction/close! app))))))
      (finally (reset! client/current nil)))))

(deftest a-suggestion-goes-into-the-line-and-none-returns-after-the-first-character
  (let [starters (fn [] (atom [["Explain this" nil {:open "Explain this"}] ["Show it live" "(live :undo) takes it back" {:open "Show it live"}]]))]
    (reset! client/current {:state (atom {}) :web-results (atom [])})
    (try
      (with-screen {:suggest #(console/suggestions %) :cols 80}
        (fn [{:keys [ui send!] :as app}]
          (reset! console/app {:starters (starters) :direct? false})
          (let [line (future (terminal/prompt! ui))]
            (is (await! #(str/includes? (shown app) "❯ Explain this")))
            (send! "\033[B" "\r")
            (is (await! #(re-find #"(?m)^❯ Show it live$" (shown app))) (shown app))
            (is (not (realized? line)) "it is not sent by itself")
            (is (not (str/includes? (shown app) "Explain this")))
            (send! " please\r")
            (is (= "Show it live please" (deref line 3000 :timeout))))
          (reset! console/app {:starters (starters) :direct? false})
          (let [line (future (terminal/prompt! ui))]
            (is (await! #(str/includes? (shown app) "Explain this")))
            (send! "x")
            (is (await! #(not (str/includes? (shown app) "Explain this"))))
            (send! "\177")
            (is (await! #(str/includes? (shown app) "❯ Ask anything · (")) (shown app))
            (is (not (str/includes? (shown app) "Explain this")))
            (send! "\r")
            (is (= "" (deref line 3000 :timeout)) "Enter on an empty line works as always"))))
      (finally (reset! console/app nil) (reset! client/current nil)))))
