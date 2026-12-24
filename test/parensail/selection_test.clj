(ns parensail.selection-test
  "Real key and mouse bytes in, a terminal emulator's cells and clipboard out."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.approval :as approval]
            [parensail.screen :as screen]
            [parensail.terminal :as terminal])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]
           [org.jline.utils ScreenTerminal]))

(def ^:private info
  {:model "example-1" :dir "/work" :session "abcdef01" :mode :workspace})

(defn- with-screen [{:keys [mouse? cols rows] :or {mouse? true cols 60 rows 16}} f]
  (let [output (ByteArrayOutputStream.)
        emulator (ScreenTerminal. cols rows)
        sent (StringBuilder.)
        unhandled (atom [])
        current (atom nil)
        ;; The console's order: an open panel, then the screen, then the session.
        shortcut! (fn [action]
                    (or (terminal/inspect! @current [{:code "(+ 1 2)" :result "3"}] action)
                        (screen/shortcut! @current action)
                        (do (swap! unhandled conj action) nil)))]
    (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" output StandardCharsets/UTF_8)]
      (.setSize term (Size. cols rows))
      (let [ui (#'terminal/start term (constantly []) (constantly nil) shortcut! (constantly info)
                                 (assoc (screen/open term false) :mouse? mouse?) #(.close term))
            sync! #(locking output
                     (let [text (.toString output StandardCharsets/UTF_8)]
                       (.reset output)
                       (.append sent text)
                       (.write emulator text)))]
        (reset! current ui)
        (f {:ui ui :term term :unhandled unhandled
            :sent #(do (sync!) (str sent))
            :cells #(let [cells (long-array (* cols rows))]
                      (sync!)
                      (.dump emulator cells nil)
                      (mapv vec (partition cols cells)))
            :send! (fn [& text] (.processInputBytes term (.getBytes ^String (str/join text) StandardCharsets/UTF_8)))
            ;; Every key in one read is handled, and painted, before Enter returns.
            :read! (fn [& text]
                     (.processInputBytes term (.getBytes ^String (str (str/join text) "\r") StandardCharsets/UTF_8))
                     (terminal/prompt! ui))})))))

(defn- text-of [cells]
  ;; A wide character's second cell holds no character.
  (str/join (keep #(let [c (ScreenTerminal/cellCodePoint %)] (when (pos? c) (Character/toString c))) cells)))

(defn- shown [{:keys [cells]}]
  (str/join "\n" (map (comp str/trimr text-of) (cells))))

(defn- highlighted [{:keys [cells]}]
  (->> (cells) (map (fn [row] (text-of (filter #(ScreenTerminal/cellInverse %) row)))) (remove empty?) vec))

(defn- at
  "The zero-based cell of the last occurrence of text on screen."
  [{:keys [cells] :as app} text]
  (or (last (keep-indexed (fn [y row]
                            (when-let [i (str/index-of (text-of row) text)]
                              [(nth (keep-indexed (fn [x c] (when (pos? (ScreenTerminal/cellCodePoint c)) x)) row) i) y]))
                          (cells)))
      (throw (ex-info (str "Not on screen: " text) {:screen (shown app)}))))

(defn- sgr [button [x y] end]
  (str "\033[<" button ";" (inc x) ";" (inc y) end))

(defn- drag [from to]
  (str (sgr 0 from "M") (sgr 32 to "M") (sgr 0 to "m")))

(defn- right [[x y] n] [(+ x n) y])

(defn- copied [{:keys [sent]}]
  (mapv #(String. (.decode (Base64/getDecoder) ^String (second %)) StandardCharsets/UTF_8)
        (re-seq #"\033\]52;c;([^\007]*)\007" (sent))))

(defn- await! [ready?]
  (loop [n 300]
    (cond (ready?) true
          (zero? n) false
          :else (do (Thread/sleep 10) (recur (dec n))))))

(deftest fullscreen-leaves-the-mouse-to-the-terminal-unless-asked
  (with-screen {:mouse? false}
    (fn [{:keys [read! sent]}]
      (is (= "one" (read! "one")))
      (is (= "two" (read! "two")))
      (is (not (re-find #"\033\[\?(1000|1002|1003|1005|1006|1015|1016)h" (sent))))))
  (with-screen {}
    (fn [{:keys [read! sent]}]
      (read! "one")
      (is (re-find #"\033\[\?1002h" (sent)))
      (is (re-find #"\033\[\?1002l[^h]*\z" (sent)) "off again as soon as the read ends"))))

(deftest leaving-restores-the-terminal-and-nothing-paints-or-tracks-afterwards
  (with-screen {}
    (fn [{:keys [ui term read! sent]}]
      (read! "one")
      (screen/leave! (:screen ui) term)
      (let [before (sent)]
        (is (str/ends-with? before "\033[?1049l"))
        (is (< (str/last-index-of before "\033[?1002h") (str/last-index-of before "\033[?1002l")))
        (is (= 1 (count (re-seq #"\033\[\?1007s\033\[\?1007l" before)) (count (re-seq #"\033\[\?1007h\033\[\?1007r" before))))
        (screen/append! (:screen ui) :styled "late output")
        (screen/draw! ui nil {})
        (screen/track! (:screen ui) term)
        (.flush term)
        (is (= before (sent)))))))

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
        (.setSize term (Size. 40 12))
        (screen/draw! ui nil {})
        (screen/shortcut! ui :copy)
        (.flush term)
        (is (= "the reply" (peek (copied app))))))))

(deftest an-approval-that-arrives-during-a-selection-stays-readable-and-keeps-the-selected-text
  (with-screen {}
    (fn [{:keys [ui send!] :as app}]
      (screen/append! (:screen ui) :styled (str/join "\n" (map #(str "entry " %) (range 30))))
      (let [answer (future (terminal/prompt! ui))]
        (try
          (is (await! #(str/includes? (shown app) "entry 29")))
          (send! (drag (at app "entry 22") (right (at app "entry 23") 7)))
          (is (await! #(= ["entry 22" "entry 23"] (highlighted app))))
          (terminal/begin! ui nil)
          (swap! (:activity ui) assoc :paused (System/nanoTime)
                 :approval (approval/layout (approval/panel {:action {:cell "(spit \"a\" 1)"} :token "1234"}) 59 16))
          (terminal/refresh! ui)
          (is (str/includes? (shown app) "/allow 1234"))
          (is (str/includes? (shown app) "(spit \"a\" 1)"))
          (send! "\033c")
          (is (await! #(= ["entry 22\nentry 23"] (copied app))))
          (send! "\r")
          (is (= "" (deref answer 3000 :timeout)))
          (finally (future-cancel answer)))))))
