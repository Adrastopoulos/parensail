(ns parensail.ui.draft-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.ui.draft :as draft])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal.impl LineDisciplineTerminal]
           [org.jline.utils AttributedString]))

(deftest vertical-editing-stays-in-the-draft-until-the-edge-of-the-displayed-text
  (with-open [terminal (LineDisciplineTerminal. "editor" "xterm-256color" (ByteArrayOutputStream.)
                                                StandardCharsets/UTF_8)]
    (let [input (LineReaderImpl. terminal "editor")
          buffer (.getBuffer input)
          view #(draft/layout input 10 2 (AttributedString. "› "))
          move! #(draft/move! input (:caret (view)) %)]
      (doseq [[text expected rows-below] [["abcdefghijk" "abc!defghijk" 1]
                                          ["界abcdefgh" "界!abcdefgh" 1]
                                          ["abcdefgh\nabc" "abc!defgh\nabc" 2]
                                          ["a\tb\n1234" "a\t!b\n1234" 1]
                                          ["0123456789abcdef" "0123456!789abcdef" 1]]]
        (.clear buffer)
        (.write buffer ^String text)
        (is (move! -1))
        (is (not (move! -1)))
        (.write buffer "!")
        (is (= expected (str buffer)))
        (dotimes [_ rows-below] (is (move! 1)))
        (is (not (move! 1))))
      (.clear buffer)
      (.write buffer "0123456789abcdefghi")
      (.cursor buffer 8)
      (is (= [2 1] ((juxt :x :y) (view))))
      (is (move! 1))
      (.write buffer "!")
      (is (= "0123456789abcdef!ghi" (str buffer))))))
