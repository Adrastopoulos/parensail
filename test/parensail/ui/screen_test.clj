(ns parensail.ui.screen-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.ui.screen :as screen]
            [parensail.ui.terminal :as terminal]
            [support.emulator :refer [at await! copied drag highlighted right sgr shown with-screen]])
  (:import [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Size Terminal]))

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

(deftest fullscreen-leaves-the-mouse-to-the-terminal-unless-asked
  (with-screen {:mouse? false}
    (fn [{:keys [read! sent]}]
      (is (= "one" (read! "one")))
      (is (= "two" (read! "two")))
      (is (not (re-find #"\033\[\?(1000|1002|1003|1005|1006|1015|1016)h" (sent))))))
  (with-screen {}
    (fn [{:keys [read! sent]}]
      (read! "one")
      (is (re-find #"\033\[\?1002h" (sent))))))

(deftest a-drag-highlights-and-copies-the-same-lines-without-the-display-gutter-or-the-draft
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (screen/append! (:screen ui) :user "Which 界界 lines?")
      (screen/append! (:screen ui) :reply "Run **this** now:\n\n```\nif ok\n  go 界 on\nend\n```")
      (reset! (:reply (:screen ui)) "whole reply")
      (read! "")
      (let [from (at app "this now")
            to (right (at app "go 界 on") 3)
            ;; Markdown itself indents a code block by two columns.
            expected "this now:\n\n  if ok\n    go 界"]
        (testing "both directions, ending on either half of a wide character"
          (doseq [keys [(drag from to) (drag from (right to 1)) (drag to from)]]
            (is (= "my draft" (read! "my " keys "\033cdraft")))
            (is (= expected (peek (copied app))))
            (is (= (remove empty? (str/split-lines expected)) (highlighted app)))
            (is (str/includes? (shown app) "Copy sent to terminal"))))
        (testing "from outside the text"
          (read! (drag [0 (second (at app "Which"))] [59 (second (at app "Which"))]) "\033c")
          (is (= "Which 界界 lines?" (peek (copied app)))))))))

(deftest a-click-selects-nothing-and-alt-c-still-copies-the-reply-without-control-characters
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (screen/append! (:screen ui) :reply "One line")
      (reset! (:reply (:screen ui)) "One\tline\r\n\033[201~\u202etwo")
      (read! "")
      (let [cell (at app "line")]
        (read! (sgr 0 cell "M") (sgr 0 cell "m") "\033c")
        (is (empty? (highlighted app)))
        (is (= ["One\tline\n[201~two"] (copied app)))
        ;; The notice added a row. A click then must not select its neighbors.
        (read! (drag cell (right cell 3)) (sgr 0 cell "M") (sgr 0 cell "m"))
        (is (empty? (highlighted app)))))))

(deftest output-that-arrives-during-a-selection-waits-below-it
  (with-screen {}
    (fn [{:keys [ui send! read!] :as app}]
      (let [{:keys [screen prompt]} ui]
        (screen/append! screen :styled (str/join "\n" (map #(str "entry " %) (range 30))))
        (reset! prompt "• streaming words\n")
        (read! "")
        (let [from (at app "entry 28")
              to (right (at app "streaming words") 8)
              answer (future (terminal/prompt! ui))]
          (try
            (send! (sgr 0 from "M") (sgr 32 to "M"))
            (is (await! #(= ["entry 28" "entry 29" "streaming"] (highlighted app))))
            (is (str/includes? (shown app) "Alt+C copy · Esc clear"))
            (is (not (str/includes? (shown app) "new output")))
            (reset! prompt nil)
            (dotimes [i 40] (screen/append! screen :styled (str "later " i)))
            (terminal/refresh! ui)
            (is (= ["entry 28" "entry 29" "streaming"] (highlighted app)))
            (is (str/includes? (shown app) "new output below"))
            (is (not (str/includes? (shown app) "later")))
            (send! (sgr 0 to "m") "\033c" (sgr 0 from "M") (sgr 0 from "m") "draft")
            (is (await! #(str/includes? (shown app) "later 39")) "a click returns to live output")
            (is (= ["entry 28\nentry 29\nstreaming"] (copied app)))
            (send! "\r")
            (is (= "draft" (deref answer 3000 :timeout)))
            (finally (future-cancel answer))))))))

(deftest the-wheel-scrolls-the-conversation-and-keeps-the-draft
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (screen/append! (:screen ui) :styled (str/join "\n" (map #(str "entry " %) (range 60))))
      (is (= "draft" (read! "dr" (str/join (repeat 5 (sgr 64 [0 1] "M"))) "aft")))
      (is (not (str/includes? (shown app) "entry 59")))
      (read! (str/join (repeat 5 (sgr 65 [0 1] "M"))))
      (is (str/includes? (shown app) "entry 59")))))

(deftest a-wheel-turn-during-a-drag-extends-it-beyond-one-page
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (screen/append! (:screen ui) :styled (str/join "\n" (map #(str "entry " %) (range 60))))
      (read! "")
      (let [end (right (at app "entry 59") 7)
            top [0 1]]
        ;; JLine calls the motion after a wheel turn a press, not a drag.
        (is (= "kept" (read! (sgr 0 end "M") (apply str (repeat 5 (sgr 64 top "M"))) (sgr 32 top "M") (sgr 0 top "m")
                             "\033c\033[6~kept")))
        (let [lines (str/split-lines (peek (copied app)))]
          (is (> (count lines) 20))
          (is (= lines (map #(str "entry " %) (range (- 60 (count lines)) 60)))))
        (is (not-empty (highlighted app)) "paging keeps the selection")))))

(deftest escape-clears-the-selection-before-it-closes-a-panel-or-stops-work
  (with-screen {}
    (fn [{:keys [ui send! unhandled] :as app}]
      (let [selection (:selection (:screen ui))
            answer (future (terminal/prompt! ui))]
        (try
          (screen/append! (:screen ui) :styled "transcript")
          (terminal/refresh! ui)
          (is (await! #(str/includes? (shown app) "transcript")))
          (send! "draft\017")
          (is (await! #(str/includes? (shown app) "clj  (+ 1 2)")))
          (send! (drag (at app "clj  (+") (at app "3")) "\033c")
          (is (await! #(seq (copied app))))
          (is (= ["clj  (+ 1 2)\n→"] (mapv #(str/replace % #"→.*" "→") (copied app))) "no panel border")
          (send! "\033")
          (is (await! #(nil? @selection)))
          (is (some? @(:inspector ui)))
          (send! "\033")
          (is (await! #(nil? @(:inspector ui))))
          (is (await! #(not (str/includes? (shown app) "clj  (+ 1 2)"))) "the transcript is back in its place")
          (is (empty? @unhandled))
          (send! (drag (at app "transcript") (right (at app "transcript") 4)))
          (is (await! #(= ["trans"] (highlighted app))))
          (send! "\033")
          (is (await! #(nil? @selection)))
          (is (empty? @unhandled))
          (send! "\033")
          (is (await! #(= [:escape] @unhandled)) "only the next Esc reaches the session")
          (send! "\r")
          (is (= "draft" (deref answer 3000 :timeout)))
          (finally (future-cancel answer)))))))

(deftest text-that-a-panel-or-resize-hides-is-never-copied
  (with-screen {}
    (fn [{:keys [ui term read!] :as app}]
      (screen/append! (:screen ui) :styled "hidden words")
      (reset! (:reply (:screen ui)) "the reply")
      (read! "")
      (let [select #(drag (at app "hidden") (right (at app "hidden") 5))]
        ;; The first Enter closes the panel.
        (read! (select) "\017\033c\r")
        (is (str/includes? (peek (copied app)) "(+ 1 2)"))
        (read! (select) "\006words\033c\003")
        (is (= "hidden words" (peek (copied app))) "the search match, not the earlier selection")
        (read! (select))
        (is (= ["hidden"] (highlighted app)))
        (.setSize ^Terminal term (Size. 40 12))
        (terminal/resize! ui 40 12)
        (screen/draw! ui nil {})
        (screen/shortcut! ui :copy)
        (is (= "the reply" (peek (copied app))))))))
