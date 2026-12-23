(ns parensail.terminal-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.commands :as commands]
            [parensail.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- with-console [f]
  (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" (ByteArrayOutputStream.)
                                            StandardCharsets/UTF_8)]
    (.setSize term (Size. 80 24))
    (.enterRawMode term)
    (let [choices (atom [])
          suggest #(commands/completions false % {:models (constantly ["example-1" "other"])})
          ui {:terminal term :input (terminal/editor term suggest #(swap! choices conj %))
              :prompt (atom "› ") :activity (atom nil)}
          send! (fn [^String text] (.processInputBytes term (.getBytes text StandardCharsets/UTF_8)))]
      (f ui send! choices))))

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

(deftest remote-text-cannot-clear-or-rewrite-the-terminal
  (is (= "busy�[2J�" (terminal/display "busy\033[2J\r"))))
