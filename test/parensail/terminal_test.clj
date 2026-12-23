(ns parensail.terminal-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream PipedInputStream PipedOutputStream]
           [org.jline.terminal Size TerminalBuilder]))

(defn- with-console [f]
  (with-open [input (PipedInputStream.)
              keyboard (PipedOutputStream. input)
              term (-> (TerminalBuilder/builder)
                       (.system false)
                       (.type "xterm-256color")
                       (.streams input (ByteArrayOutputStream.))
                       (.size (Size. 80 24))
                       .build)]
    (.enterRawMode term)
    (let [ui {:terminal term :input (#'terminal/editor term false)
              :confirmation (#'terminal/editor term true)
              :phase (volatile! :idle) :watcher (volatile! nil) :discarded? (volatile! false)}
          send! (fn [^String text] (.write keyboard (.getBytes text "UTF-8")) (.flush keyboard))]
      (binding [*err* (java.io.StringWriter.)] (f ui send!)))))

(deftest a-paste-is-one-editable-message-not-an-approval-or-another-turn
  (with-console
    (fn [ui send!]
      (let [prompt "Read this!\n\ny\nKeep the \\path and indentation  "]
        (send! (str "\033[200~" prompt "\033[201~\r"))
        (is (= prompt (terminal/prompt! ui false)))
        (send! "\r")
        (is (false? (terminal/confirm! ui "Run?")))
        (send! "next\r")
        (is (= "next" (terminal/prompt! ui false)))))))

(deftest arrow-edits-and-history-never-mix-messages-with-approval-answers
  (with-console
    (fn [ui send!]
      (send! "aZ\033[Db\033[C!\r")
      (is (= "abZ!" (terminal/prompt! ui false)))
      (send! "y\r")
      (is (true? (terminal/confirm! ui "Run?")))
      (send! "\033[A\r")
      (is (false? (terminal/confirm! ui "Run?")))
      (send! "\033[A\r")
      (is (= "abZ!" (terminal/prompt! ui false)))
      (send! "one\033\rtwo\r")
      (is (= "one\ntwo" (terminal/prompt! ui false))))))
