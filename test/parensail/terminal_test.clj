(ns parensail.terminal-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.commands :as commands]
            [parensail.editor :as editor]
            [parensail.interaction :as interaction]
            [parensail.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- with-console [f]
  (let [output (ByteArrayOutputStream.)]
    (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" output
                                              StandardCharsets/UTF_8)]
      (.setSize term (Size. 80 24))
      (.enterRawMode term)
      (let [choices (atom [])
            suggest #(commands/completions false % {:models (constantly ["example-1" "other"])
                                                    :files (constantly ["lib/first.clj" "lib/second.clj"])})
            ui {:terminal term :input (editor/create term suggest #(swap! choices conj %) identity)
                :prompt (atom "› ") :activity (atom nil)}
            send! (fn [^String text] (.processInputBytes term (.getBytes text StandardCharsets/UTF_8)))]
        (f (assoc ui :output output) send! choices)))))

(deftest pasted-approval-text-cannot-execute-a-shortcut-or-submit-another-turn
  (with-console
    (fn [ui send! choices]
      (let [prompt "Read this!\n\ny\nKeep the \\path and indentation  "]
        (send! (str "\033[200~" prompt "\033[201~\r"))
        (is (= prompt (terminal/prompt! ui)))
        (is (empty? @choices))
        (send! "next\r")
        (is (= "next" (terminal/prompt! ui)))))))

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

(deftest menu-navigation-commits-only-selected-commands-and-keeps-file-mentions-in-the-draft
  (with-console
    (fn [ui send! _]
      (send! "/tr\t\033[B\033[B\r")
      (is (= ["/trace" "full"] (commands/parse (terminal/prompt! ui))))
      (send! "Check @lib\033[B\rand fix it\r")
      (is (= "Check @lib/second.clj and fix it" (terminal/prompt! ui))))))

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
