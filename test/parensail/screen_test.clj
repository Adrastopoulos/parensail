(ns parensail.screen-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.screen :as screen])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(deftest reversing-a-scroll-gesture-returns-to-live-output-even-when-scrolling-adds-a-status-row
  (let [output (ByteArrayOutputStream.)]
    (with-open [terminal (LineDisciplineTerminal. "terminal" "xterm-256color" output StandardCharsets/UTF_8)]
      (.setSize terminal (Size. 70 12))
      (let [screen (screen/open terminal false)
            ui {:terminal terminal :screen screen :input (LineReaderImpl. terminal "editor")}
            frame (fn []
                    (.reset output)
                    (screen/shortcut! ui :repaint)
                    (screen/draw! ui nil {})
                    (.toString output StandardCharsets/UTF_8))]
        (screen/append! screen :styled (str/join "\n" (map #(str "entry " %) (range 30))))
        (is (str/includes? (frame) "entry 29"))
        (doseq [[up down] [[:up :down] [:back :forward]]]
          (screen/shortcut! ui up)
          (is (not (str/includes? (frame) "entry 29")))
          (screen/shortcut! ui down)
          (is (str/includes? (frame) "entry 29")))
        (screen/append! screen :styled "continuing the live reply")
        (is (str/includes? (frame) "continuing the live reply"))))))
