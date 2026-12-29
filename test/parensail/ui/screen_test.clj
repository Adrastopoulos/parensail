(ns parensail.ui.screen-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.screen :as screen]
            [parensail.ui.terminal :as terminal])
  (:import [org.jline.reader.impl LineReaderImpl]))

(deftest reversing-a-scroll-gesture-returns-to-live-output-even-when-scrolling-adds-a-status-row
  (with-open [terminal (terminal/virtual 70 12)]
    (let [painted (atom nil)
          screen (screen/open terminal false {:paint! #(reset! painted %)})
          ui {:terminal terminal :screen screen :input (LineReaderImpl. terminal "editor")}
          frame (fn []
                  (screen/draw! ui nil {})
                  (str/join "\n" (:rows @painted)))]
      (screen/append! screen :styled (str/join "\n" (map #(str "entry " %) (range 30))))
      (is (str/includes? (frame) "entry 29"))
      (doseq [[up down] [[:up :down] [:back :forward]]]
        (screen/shortcut! ui up)
        (is (not (str/includes? (frame) "entry 29")))
        (screen/shortcut! ui down)
        (is (str/includes? (frame) "entry 29")))
      (screen/append! screen :styled "continuing the live reply")
      (is (str/includes? (frame) "continuing the live reply")))))
