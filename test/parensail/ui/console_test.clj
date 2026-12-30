(ns parensail.ui.console-test
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.client :as client]
            [parensail.ui.console :as console]
            [support.emulator :refer [await! shown with-screen]]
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
