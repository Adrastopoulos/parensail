(ns parensail.ui.terminal-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.ui.editor :as editor]
            [parensail.ui.client :as client]
            [parensail.ui.interaction :as interaction]
            [parensail.ui.terminal :as terminal]))

(def ^:private invoices
  [{:id "abcdef01-1234-5678-9012-345678901234" :updated-at 2000 :title "Invoice rounding draft"}
   {:id "abcdef01-4321-5678-9012-345678901234" :updated-at 1000 :interrupted? true
    :title "Invoice rounding fix /exit"}])

(defn- with-picker [recent files shortcut! f]
  (let [output (StringBuffer.)]
    (with-open [term (terminal/virtual 80 24)]
      (let [registry (commands/registry builtins/all false)
            suggest #(commands/completions registry % {:models (constantly ["other" "example-1"]) :model "example-1"
                                                       :recent recent :directories {"" ["docs"] "docs/" ["old"]}
                                                       :files files})
            ui (terminal/open term suggest shortcut! nil
                              {:inline? true :paint! (constantly nil) :print! #(.append output (str % "\n"))})]
        (f (assoc ui :output output) #(terminal/input! ui %))))))

(defn- with-catalog [recent f]
  (with-picker recent (constantly ["lib/first.clj" "lib/second.clj"]) identity f))

(defn- with-console [f]
  (with-catalog (constantly invoices) f))

(deftest arrow-history-on-resume-is-conversation-local-and-never-recalls-executable-commands
  (with-console
    (fn [ui send!]
      (let [history [{:role "assistant" :content "never show this"}
                     {:role "user" :content "inspect twice"}
                     {:role "tool" :content "overwrite the draft"}
                     {:role "user" :content " (permissions :full)"}
                     {:role "user" :content "/permissions full"}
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
    (fn [ui send!]
      (let [prompt "Read this!\n\ny\nKeep the \\path and indentation  "]
        (send! (str "\033[200~" prompt "\033[201~\r"))
        (is (= prompt (terminal/prompt! ui)))
        (send! "next\r")
        (is (= "next" (terminal/prompt! ui)))))))

(deftest an-interrupted-draft-can-be-recalled-and-edited-without-submitting-it
  (with-console
    (fn [ui send!]
      (send! "half\033\r  a draft\003")
      (is (= ::terminal/interrupt (terminal/prompt! ui)))
      (send! "\033[A!\r")
      (is (= "half\n  a draft!" (terminal/prompt! ui))))))

(deftest tab-completes-functions-and-model-names-without-submitting-them
  (with-console
    (fn [ui send!]
      (send! "/sta\t\r")
      (is (= "/status" (terminal/prompt! ui)))
      (send! "/model exa\t\r")
      (is (= "/model example-1" (terminal/prompt! ui))))))

(deftest enter-on-a-prefix-does-not-run-a-function-or-lose-a-required-argument
  (with-console
    (fn [ui send!]
      (doseq [[input expected] [["/qui\033[D\033[C\r\025keep working" "keep working"]
                                ["/stop" "/stop"]
                                ["/sta\r" "/status"]
                                ["/allow\rtwo words" "/allow-read two words"]
                                ["/mo\rex\t" "/model example-1"]
                                ["/model\r" "/model example-1"]
                                ["/model\roth" "/model other"]
                                ["/model\r\033[B" "/model other"]
                                ["/model unlisted-2" "/model unlisted-2"]
                                ["/cd do\r" "/cd docs/"]
                                ["/cd docs/" "/cd docs/"]
                                ["/cd docs/\t" "/cd docs/old/"]
                                ["/btw what does @lib/first.clj do?" "/btw what does @lib/first.clj do?"]
                                ["/btw explain @lib/first" "/btw explain @lib/first"]
                                ["/unknown thing" "/unknown thing"]
                                ["(count (models))" "(count (models))"]
                                ["/tmp/a.txt is what?" "/tmp/a.txt is what?"]]]
        (send! (str input "\r"))
        (is (= expected (terminal/prompt! ui)))))))

(deftest menu-navigation-commits-only-selected-commands-and-keeps-file-mentions-in-the-draft
  (with-console
    (fn [ui send!]
      (send! "/tr\t\033[B\033[B\r")
      (is (= "/trace full" (terminal/prompt! ui)))
      (send! "Check @lib\033[B\rand fix it\r")
      (is (= "Check @lib/second.clj and fix it" (terminal/prompt! ui))))))

(deftest resume-selection-replaces-the-whole-filter-with-only-the-chosen-id
  (with-console
    (fn [ui send!]
      (let [older (:id (second invoices))
            chosen (str "/resume " older)
            submit (fn [keys] (send! (str keys "\r")) (terminal/prompt! ui))]
        (is (= "/resume" (submit "/resume")))
        (is (= "/resume \"ABCDEF01\"" (submit "/resume \"ABCDEF01\"")))
        (is (= "/resume unmatched title" (submit "/resume unmatched title")))
        (doseq [keys ["/resume  INVOICE rounding  \033[B" "/resume \"INVOICE rounding\033[B" "/resume ABCDEF01\033[A"
                      "/resume \"invoice rounding\033[B\t\t"
                      ;; The marked row fills the line first. A second Enter runs it.
                      "/resume ABCDEF01-4321\r" "/resume rounding fix\r"]]
          (is (= chosen (submit keys)) keys))))))

(deftest resume-can-select-an-older-session-beyond-the-first-page
  (let [items (concat (for [i (range 25)]
                        {:id (format "%08d-1234-5678-9012-345678901234" i)
                         :updated-at 3000 :title "Newer"}) invoices)]
    (with-catalog (constantly items)
      (fn [ui send!]
        (send! "/resume \033[A\r")
        (is (= (str "/resume " (:id (last items))) (terminal/prompt! ui)))))))

(deftest a-stream-commits-each-formatted-block-once-without-losing-the-next-prompt
  (with-console
    (fn [ui send!]
      (let [stream (terminal/stream ui)]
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
  (with-picker nil (constantly []) (fn [action] (case action :chat? true :dequeue "last request" nil))
    (fn [ui send!]
      (send! "say \"done\" next\021")
      (is (= "/queue say \"done\" next" (terminal/prompt! ui)))
      (send! "\033[1;3A!\r")
      (is (= "last request!" (terminal/prompt! ui)))
      (send! "new\033[1;3A draft\r")
      (is (= "new draft" (terminal/prompt! ui)))
      (send! "\033[200~hold \021 submit\033[201~\r")
      (is (= "hold \021 submit" (terminal/prompt! ui))))))

(deftest stopping-work-can-restore-pending-text-but-never-replaces-an-existing-draft
  (doseq [[input expected] [["" "verify!"] ["separate draft" "separate draft!"]]]
    (let [stopped (promise)]
      (with-picker nil (constantly []) #(when (= % :escape) (deliver stopped true) "verify")
        (fn [ui send!]
          (let [answer (future (terminal/prompt! ui))]
            (try
              (send! (str input "\033"))
              (is (true? (deref stopped 3000 false)))
              (send! "!\r")
              (is (= expected (deref answer 3000 :timeout)))
              (finally (future-cancel answer)))))))))

(deftest a-failed-command-shows-the-final-assertion-even-after-a-long-traceback
  (with-console
    (fn [ui _]
      (let [{:keys [event!]} (interaction/events ui false)
            traceback (str "Traceback\n" (.repeat "deep stack\n" 1000) "assert price == 179\nAssertionError\n")
            shown #(str/replace (str (:output ui)) #"\033\[[0-9;]*m" "")]
        (terminal/begin! ui nil)
        (doseq [event [{:type :cell :code "(host/run \"check\")" :title "Check prices"} {:type :status :text "Evaluating"}
                       {:type :command :args ["python3" "price.py"]} {:type :exit :exit 1 :out traceback}
                       {:type :result :text "{:exit 1}"}]]
          (event! event))
        (is (re-find #"✓ Check prices  python3 price.py\n  · python3 price.py +exit 1\n" (shown)) "the cell dealt with the failure")
        (doseq [event [{:type :cell :code "(sh! \"check\")" :title "Check again"} {:type :status :text "Evaluating"}
                       {:type :result :text "…" :failed {:cause traceback :exit 2}}]]
          (event! event))
        (is (re-find #"✗ Check again +exit 2\n(?: +deep stack\n)+ +assert price == 179\n.*AssertionError\n" (shown)))))))

(deftest a-command-label-starts-with-the-command-and-not-with-the-directory-it-is-in-anyway
  (with-console
    (fn [ui _]
      (reset! client/current {:settings {:workspace "/work/my shop"}})
      (let [{:keys [event!]} (interaction/events ui false)
            home (System/getProperty "user.home")
            shown #(str/replace (str (:output ui)) #"\033\[[0-9;]*m" "")]
        (terminal/begin! ui nil)
        (doseq [[title line] [["Quoted" "cd '/work/my shop' && make a"] ["Plain" (str "cd /work/my shop && ls " home "/notes")]
                              ["Elsewhere" "cd /work/my shop/api && make b"]]
                event [{:type :cell :code "x" :title title} {:type :status :text "Evaluating"}
                       {:type :command :args [line]} {:type :exit :exit 0 :out ""} {:type :result :text "nil"}]]
          (event! event))
        (is (re-find #"✓ Quoted  make a" (shown)))
        (is (re-find #"✓ Plain  ls ~/notes" (shown)))
        (is (re-find #"✓ Elsewhere  cd /work/my shop/api && make b" (shown)))))))

(deftest an-unfinished-form-continues-on-the-next-line-instead-of-running
  (with-console
    (fn [ui send!]
      (doseq [[keys expected] [["(+ 1\r2)\r" "(+ 1\n2)"]
                               ["(str \")\r\")\r" "(str \")\n\")"]
                               ["(inc 1))\r" "(inc 1))"]
                               ["(::missing/key {})\r" "(::missing/key {})"]
                               ["(inc 1) ::missing/key\r" "(inc 1) ::missing/key"]
                               ["fix (this\r" "fix (this"]]]
        (send! keys)
        (is (= expected (terminal/prompt! ui)))))))

(deftest leaving-history-search-or-typing-an-unbound-meta-key-does-not-cancel-a-turn
  (let [interrupts (atom 0)]
    (with-picker nil (constantly []) #(when (= % :escape) (swap! interrupts inc))
      (fn [ui send!]
        (send! "previous answer\r")
        (is (= "previous answer" (terminal/prompt! ui)))
        (send! "\022prev\033\005!\r")
        (is (= "previous answer!" (terminal/prompt! ui)))
        (send! "retain \033mthis draft\r")
        (is (= "retain this draft" (terminal/prompt! ui)))
        (is (zero? @interrupts))))))

(deftest compact-traces-fit-the-terminal-and-preserve-the-full-cell
  (with-console
    (fn [ui send!]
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
        (is (re-find #"clj \(slurp " (output)))
        (is (re-find #"→ ok�\[2J x+" (output)))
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
    (fn [ui _]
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

(deftest file-picker-replaces-the-entire-quoted-span
  (let [path "src/a b/🔎 \"quote\" \\file.clj"
        paths (concat (for [i (range 120)] (str i "/src/a b.clj")) [path])]
    (with-picker nil (constantly paths) identity
      (fn [ui send!]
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
        (fn [ui send!]
          (send! (str "Check @\033[B\024" key "next\r"))
          (is (= (str "Check " expected "next") (terminal/prompt! ui))))))))
