(ns parensail.terminal-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.editor :as editor]
            [parensail.interaction :as interaction]
            [parensail.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(def ^:private invoices
  [{:id "abcdef01-1234-5678-9012-345678901234" :updated-at 2000 :title "Invoice rounding draft"}
   {:id "abcdef01-4321-5678-9012-345678901234" :updated-at 1000 :interrupted? true
    :title "Invoice rounding fix /exit"}])

(defn- with-picker [recent files shortcut! f]
  (let [output (ByteArrayOutputStream.)]
    (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" output
                                              StandardCharsets/UTF_8)]
      (.setSize term (Size. 80 24))
      (.enterRawMode term)
      (let [choices (atom [])
            registry (commands/registry builtins/all false)
            suggest #(commands/completions registry % {:models (constantly ["example-1" "other"])
                                                       :recent recent
                                                       :files files})
            panel (atom nil)
            ui {:terminal term :input (editor/create term suggest #(swap! choices conj %) shortcut! panel)
                :prompt (atom nil) :panel panel :activity (atom nil)}
            send! (fn [^String text] (.processInputBytes term (.getBytes text StandardCharsets/UTF_8)))]
        (f (assoc ui :output output) send! choices)))))

(defn- with-catalog [recent f]
  (with-picker recent (constantly ["lib/first.clj" "lib/second.clj"]) identity f))

(defn- with-console [f]
  (with-catalog (constantly invoices) f))

(deftest arrow-history-on-resume-is-conversation-local-and-never-recalls-executable-commands
  (with-console
    (fn [ui send! _]
      (let [history [{:role "assistant" :content "never show this"}
                     {:role "user" :content "inspect twice"}
                     {:role "tool" :content "overwrite the draft"}
                     {:role "user" :content " /allow 1111 session"}
                     {:role "user" :content "hidden\033[2J"}]]
        (editor/restore-prompts! (:input ui) history "ask me first")
        (send! "\033[A!\r")
        (is (= "ask me first!" (terminal/prompt! ui)))
        (editor/restore-prompts! (:input ui) history nil)
        (send! "\033[A again\r")
        (is (= "inspect twice again" (terminal/prompt! ui)))
        (editor/restore-prompts! (:input ui) [] nil)
        (send! "\033[Aclean\r")
        (is (= "clean" (terminal/prompt! ui)))))))

(deftest pasted-approval-text-cannot-execute-a-shortcut-or-submit-another-turn
  (with-console
    (fn [ui send! choices]
      (let [prompt "Read this!\n\ny\nKeep the \\path and indentation  "]
        (send! (str "\033[200~" prompt "\033[201~\r"))
        (is (= prompt (terminal/prompt! ui)))
        (is (empty? @choices))
        (send! "next\r")
        (is (= "next" (terminal/prompt! ui)))))))

(deftest an-interrupted-draft-can-be-recalled-and-edited-without-submitting-it
  (with-console
    (fn [ui send! choices]
      (send! "half\033\r  a draft\003")
      (is (= ::terminal/interrupt (terminal/prompt! ui)))
      (send! "\033[A!\r")
      (is (= "half\n  a draft!" (terminal/prompt! ui)))
      (is (empty? @choices)))))

(deftest deciding-on-a-request-preserves-the-draft-and-keeps-history-clean
  (with-console
    (fn [ui send! choices]
      (send! "aZ\033[D\033yb\033[C!\r")
      (is (= "abZ!" (terminal/prompt! ui)))
      (is (= [true] @choices))
      (send! "\033[A\r")
      (is (= "abZ!" (terminal/prompt! ui)))
      (send! "one\033\rtwo\r")
      (is (= "one\ntwo" (terminal/prompt! ui))))))

(deftest tab-completes-commands-and-model-names-without-submitting-them
  (with-console
    (fn [ui send! _]
      (send! "/sta\t\r")
      (is (= ["/status"] (commands/parse (terminal/prompt! ui))))
      (send! "/model exa\t\r")
      (is (= ["/model" "example-1"] (commands/parse (terminal/prompt! ui)))))))

(deftest enter-on-a-prefix-does-not-run-a-command-or-lose-a-required-argument
  (with-console
    (fn [ui send! _]
      (doseq [[input expected] [["/ex\033[D\033[C\r\025keep working" [nil "keep working"]]
                                ["/stop" ["/stop"]]
                                ["/sta\r" ["/status"]]
                                ["/fi\033[B\rvalue" ["/find" "value"]]
                                ["/search\rtwo words" ["/search" "two words"]]
                                ["/mo\rex\t" ["/model" "example-1"]]
                                ["/model" ["/model"]]]]
        (send! (str input "\r"))
        (is (= expected (commands/parse (terminal/prompt! ui))))))))

(deftest menu-navigation-commits-only-selected-commands-and-keeps-file-mentions-in-the-draft
  (with-console
    (fn [ui send! _]
      (send! "/tr\t\033[B\033[B\r")
      (is (= ["/trace" "full"] (commands/parse (terminal/prompt! ui))))
      (send! "Check @lib\033[B\rand fix it\r")
      (is (= "Check @lib/second.clj and fix it" (terminal/prompt! ui))))))

(deftest resume-selection-replaces-the-whole-filter-with-only-the-chosen-id
  (with-console
    (fn [ui send! _]
      (let [older (:id (second invoices))
            submit (fn [keys] (send! (str keys "\r")) (commands/parse (terminal/prompt! ui)))]
        (is (= ["/resume"] (submit "/resume")))
        (is (= ["/resume"] (submit "/res\t")))
        (is (= ["/resume" "ABCDEF01"] (submit "/resume ABCDEF01")))
        (is (= ["/resume" "invoice rounding"] (submit "/resume invoice rounding")))
        (is (= ["/resume" older] (submit "/resume  INVOICE rounding  \033[B")))
        (is (= ["/resume" older] (submit "/resume ABCDEF01\033[A")))
        (is (= ["/resume" "rounding fix"] (submit "/resume rounding fix")))
        (is (= ["/resume" older] (submit "/resume invoice rounding\033[B\t\t")))
        (is (= ["/resume" "ABCDEF01-4321"] (submit "/resume ABCDEF01-4321  ")))
        (is (= ["/resume" (str older " extra")] (submit "/resume invoice rounding\033[B\textra")))
        (is (= ["/resume" "unmatched title"] (submit "/resume unmatched title")))))))

(deftest resume-can-select-an-older-session-beyond-the-first-page
  (let [items (concat (for [i (range 25)]
                        {:id (format "%08d-1234-5678-9012-345678901234" i)
                         :updated-at 3000 :title "Newer"}) invoices)]
    (with-catalog (constantly items)
      (fn [ui send! _]
        (send! "/resume \033[A\r")
        (is (= ["/resume" (:id (last items))] (commands/parse (terminal/prompt! ui))))))))

(deftest a-stream-commits-each-formatted-block-once-without-losing-the-next-prompt
  (with-console
    (fn [ui send! _]
      (let [stream (terminal/stream (assoc ui :color? true))]
        (doseq [chunk ["Check **my" " result**.\n\n" "| Price | Off |\n" "|---|---|\n" "| 199 | 10% |\n" nil]]
          (stream chunk))
        (let [out (str (:output ui))]
          (is (= 1 (count (re-seq #"my result" out))))
          (is (= 1 (count (re-seq #"10%" out))))
          (is (not (re-find #"\*\*|\|---" out))))
        (send! "another request\r")
        (is (= "another request" (terminal/prompt! ui)))))))

(deftest remote-text-cannot-clear-or-rewrite-the-terminal
  (is (= "busy�[2J�" (terminal/display "busy\033[2J\r"))))

(deftest the-keyboard-queue-path-does-not-run-input-or-trigger-inside-bracketed-paste
  (with-picker nil (constantly []) (fn [action] (case action :chat? true :dequeue "/queue last request" nil))
    (fn [ui send! _]
      (send! "do this next\021")
      (is (= "/queue do this next" (terminal/prompt! ui)))
      (send! "\033[1;3A!\r")
      (is (= "/queue last request!" (terminal/prompt! ui)))
      (send! "new\033[1;3A draft\r")
      (is (= "new draft" (terminal/prompt! ui)))
      (send! "\033[200~hold \021 submit\033[201~\r")
      (is (= "hold \021 submit" (terminal/prompt! ui))))))

(deftest stopping-work-can-restore-pending-text-but-never-replaces-an-existing-draft
  (doseq [[input expected] [["" "/queue verify!"] ["separate draft" "separate draft!"]]]
    (let [stopped (promise)]
      (with-picker nil (constantly []) #(when (= % :escape) (deliver stopped true) "/queue verify")
        (fn [ui send! _]
          (let [answer (future (terminal/prompt! ui))]
            (try
              (send! (str input "\033"))
              (is (true? (deref stopped 3000 false)))
              (send! "!\r")
              (is (= expected (deref answer 3000 :timeout)))
              (finally (future-cancel answer)))))))))

(deftest a-failed-command-shows-the-final-assertion-even-after-a-long-traceback
  (with-console
    (fn [ui _ _]
      (terminal/command-result! ui 1 (str "Traceback\n" (.repeat "deep stack\n" 1000)
                                          "assert price == 179\nAssertionError\n"))
      (is (re-find #"exit 1.*AssertionError" (str (:output ui))))
      (is (re-find #"assert price == 179" (str (:output ui)))))))

(deftest leaving-history-search-or-typing-an-unbound-meta-key-does-not-cancel-a-turn
  (let [interrupts (atom 0)]
    (with-picker nil (constantly []) #(when (= % :escape) (swap! interrupts inc))
      (fn [ui send! _]
        (send! "previous answer\r")
        (is (= "previous answer" (terminal/prompt! ui)))
        (send! "\022prev\033\005!\r")
        (is (= "previous answer!" (terminal/prompt! ui)))
        (send! "retain \033mthis draft\r")
        (is (= "retain this draft" (terminal/prompt! ui)))
        (is (zero? @interrupts))))))

(deftest compact-traces-fit-the-terminal-and-preserve-the-full-cell
  (with-console
    (fn [ui send! _]
      (let [{:keys [trace event! cells]} (interaction/events ui false)
            output #(str (:output ui))
            code "(slurp\n  \"src/example.clj\")"
            result (str "ok\033[2J\n" (apply str (repeat 120 \x)) "tail")]
        (terminal/begin! ui nil)
        (event! {:type :status :text "Thinking"})
        (is (= "Thinking" (:phase @(:activity ui))))
        (event! {:type :cell :code code})
        (event! {:type :status :text "Evaluating"})
        (event! {:type :result :text result})
        (is (= {:code code :result result} (peek @cells)))
        (is (re-find #"clj  \(slurp " (output)))
        (is (re-find #"→  ok�\[2J x+…" (output)))
        (is (not (re-find #"tail" (output))))
        (reset! trace "quiet")
        (event! {:type :cell :code "hidden"})
        (event! {:type :result :text "hidden"})
        (is (not (re-find #"hidden" (output))))
        (reset! trace "full")
        (event! {:type :result :text result})
        (is (re-find #"tail" (output)))
        (send! "next\r")
        (is (= "next" (terminal/prompt! ui)))))))

(deftest only-launched-model-cells-count-and-only-results-are-remembered
  (with-console
    (fn [ui _ _]
      (let [{:keys [event! cells]} (interaction/events ui false)
            evaluating! #(event! {:type :status :text "Evaluating"})
            launched #(:cells @(:activity ui))]
        (terminal/begin! ui nil)
        (event! {:type :cell :code "redirected"})
        (is (zero? (launched)))
        (event! {:type :result :text "Not run." :error? true})
        (evaluating!) ; direct /repl after a correction
        (is (zero? (launched)))
        (is (empty? @cells))
        (event! {:type :cell :code "(/ 1 0)"})
        (evaluating!)
        (evaluating!)
        (is (= 1 (launched)))
        (event! {:type :result :text "Error: Divide by zero"})
        (event! {:type :cell :code "blocked"})
        (event! {:type :result :error? true :text "Cell declined."})
        (is (= 1 (launched)))
        (event! {:type :cell :code "host request"})
        (evaluating!)
        (event! {:type :result :error? true :text "Host request declined."})
        (is (= 2 (launched)))
        (event! {:type :cell :code "interrupted"})
        (evaluating!)
        (event! {:type :result :error? true :text "Interrupted"})
        (evaluating!)
        (is (= 3 (launched)))
        (is (= [{:code "(/ 1 0)" :result "Error: Divide by zero"}] @cells))))))

(deftest approval-pauses-work-and-shows-code-even-in-quiet-mode
  (with-console
    (fn [ui send! _]
      (let [pending (atom nil)
            {:keys [approve event!] :as app} (interaction/begin ui pending {:trace "quiet"})
            activity (:activity ui)
            code "(inc 1234)"]
        (try
          (terminal/begin! ui nil)
          (event! {:type :cell :code code})
          (let [waiting (promise)
                started (:started @activity)]
            (add-watch activity :approval
                       (fn [_ _ _ state] (when (:paused state) (deliver waiting state))))
            (let [answer (future (approve {:cell code}))]
              (try
                (let [state (deref waiting 3000 nil)]
                  (is (= "Cell approval" (:phase state)))
                  (is (= 0 (:cells state)))
                  (send! "/status\r")
                  (is (= "/status" (terminal/prompt! ui)))
                  (is (re-find #"inc 1234" (str (:output ui))))
                  (is (interaction/decide! pending nil true))
                  (is (true? (deref answer 3000 nil)))
                  (is (nil? (:paused @activity)))
                  (is (= "Working" (:phase @activity)))
                  (is (< started (:started @activity))))
                (finally (future-cancel answer)))))
          (finally (interaction/close! app)))))))

(deftest file-picker-replaces-the-entire-quoted-span
  (let [path "src/a b/🔎 \"quote\" \\file.clj"
        paths (concat (for [i (range 120)] (str i "/src/a b.clj")) [path])]
    (with-picker nil (constantly paths) identity
      (fn [ui send! _]
        (send! "🔎 check\033\rhere @\"src/a b\tand fix it\r")
        (is (= (str "🔎 check\nhere @" (pr-str path) " and fix it") (terminal/prompt! ui)))))))

(deftest refreshed-file-menu-never-reuses-a-selected-position
  ;; Use the shortcut callback to publish a snapshot between key presses.
  (doseq [[fresh key expected] [[["b" "c"] "\r" "@b "]
                                [["b" "c"] "\t" "@b "]
                                [["a" "c"] "\r" "@"]
                                [["a" "c"] "\t" "@"]
                                [[] "\r" "@"]]]
    (let [files (atom ["a" "b"])]
      (with-picker nil #(deref files) (fn [action] (when (= :trace action) (reset! files fresh)))
        (fn [ui send! _]
          (send! (str "Check @\033[B\024" key "next\r"))
          (is (= (str "Check " expected "next") (terminal/prompt! ui))))))))
