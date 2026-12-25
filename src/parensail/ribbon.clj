(ns parensail.ribbon
  "Pure composer chrome. Budget terminal columns, not UTF-16 positions or ANSI bytes."
  (:require [clojure.string :as str])
  (:import [java.util Locale]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(def ^:private normal AttributedStyle/DEFAULT)
(def ^:private muted (.faint normal))
(def ^:private accent (.bold (.foreground normal AttributedStyle/CYAN)))
(def ^:private positive (.foreground normal AttributedStyle/GREEN))
(def ^:private warning (.foreground normal AttributedStyle/YELLOW))
(def ^:private critical (.bold (.foreground normal AttributedStyle/RED)))

(defn- safe [s]
  (str/replace (str s) #"[\p{Cntrl}\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defn- cols [s] (.columnLength (AttributedString. ^String s)))

(defn- fit [s width]
  (let [a (AttributedString. ^String s)]
    (cond
      (not (pos? width)) ""
      (<= (.columnLength a) width) s
      :else (str (.columnSubSequence a 0 (dec width)) "…"))))

(defn- directory [path n]
  (if (<= (cols path) n)
    path
    (let [pieces (str/split path #"/")
          tail (str "…/" (str/join "/" (take-last 2 pieces)))
          leaf (last pieces)]
      (cond
        (<= (cols tail) n) tail
        (<= (+ 2 (cols leaf)) n) (str "…/" leaf)
        :else (fit leaf n)))))

(defn path [workspace]
  (let [dir (safe workspace)
        home (System/getProperty "user.home")]
    (cond (= dir home) "~"
          (str/starts-with? dir (str home "/")) (str "~" (subs dir (count home)))
          :else dir)))

(defn tokens [n]
  (cond
    (nil? n) "—"
    (< n 1000) (str n)
    :else (let [k (if (< n 1000000) 1000 1000000)
                value (String/format Locale/ROOT "%.1f" (object-array [(/ (double n) k)]))]
            (str (str/replace value #"\.0$" "") (if (= k 1000) "k" "M")))))

(defn percent [n limit]
  (when (and n limit) (quot (*' 100 n) limit)))

(defn- row [color? & spans]
  (let [out (AttributedStringBuilder.)]
    (doseq [[s style] spans :when (seq s)]
      (.append out ^String s ^AttributedStyle (if color? style normal)))
    (.toAttributedString out)))

(defn- meter [pct]
  (let [on (min 8 (quot (+ (*' 8 pct) 99) 100))]
    (str (.repeat "▰" (int on)) (.repeat "▱" (int (- 8 on))))))

(defn- context-label [width n window]
  (let [pct (percent n window)
        usage (str (tokens n) (when window (str "/" (tokens window))))
        label (cond
                (and pct (>= width 74)) (str "ctx " usage "  " (meter pct) " " pct "%")
                (and pct (>= width 52)) (str "ctx " usage " · " pct "%")
                pct (str "ctx " pct "%")
                :else (str "ctx " usage))]
    [label (cond (and pct (>= pct 95)) critical (and pct (>= pct 80)) warning :else muted)]))

(defn- bottom [width {:keys [model effort running-effort activity input window color? direct? mode omitted]}]
  (let [[right style] (if direct? ["Clojure REPL" muted] (context-label width input window))
        right (if (and (not direct?) (pos? (or omitted 0)) (>= width 72))
                (str omitted " omitted · " right) right)
        available (max 1 (- width (cols right) 2))
        next-level (or (not-empty (safe effort)) "default")
        level (str " · " (when (and activity running-effort (not= next-level running-effort))
                           (str (safe running-effort) " → ")) next-level)
        level (when (and (not direct?) (>= (- available (cols level)) 9)) level)
        model (fit (if direct? (name mode) (safe model)) (- available (count level)))
        gap (- width (cols model) (count level) (cols right))]
    (row color? [model accent] [level muted] [(when (pos? gap) (.repeat " " gap)) normal]
         [(when (pos? gap) right) style])))

(defn- top [width {:keys [dir branch changed mode color? interrupted? unsaved? scratch? session build]}]
  (let [mode-name (case mode :read-only "read-only" :full "full access" :auto "auto" :ask "ask" "workspace")
        id (when (and session (>= width 32)) (str "#" session))
        launch (when (and build (>= width 72))
                 (let [{:keys [mode revision]} build]
                   (cond
                     (= mode :source) "source"
                     revision (str "jar " (subs revision 0 (min 7 (count revision))) (when (str/ends-with? revision "-dirty") "*"))
                     (= mode :installed) "installed")))
        state (str/join " · " (remove nil? [launch
                                            (cond interrupted? "interrupted" unsaved? "no history")
                                            (when (or (not= mode-name "workspace") (not id)) mode-name)]))
        id (or id "")
        right (fit state (max 0 (- width (cols id) 15)))
        right (if (and (seq right) (seq id)) (str right "  ") right)
        budget (- width (cols right) (cols id) 3)
        dirty (when (and (pos? (or changed 0)) (> budget 16)) (str " ±" changed))
        ref (when (and branch (> budget 22)) (str "  " (fit (safe branch) (min 28 (quot budget 3)))))
        path-width (- budget (cols (str ref)) (count dirty))
        room (max 1 path-width)
        here (if scratch? (fit (if (>= room 18) "Scratch · /cd DIR" "Scratch") room) (directory dir room))
        gap (- width 2 (cols here) (cols (str ref)) (count dirty) (cols right) (cols id))]
    (row color? [here (.bold normal)] [ref positive] [dirty warning]
         [(str " " (.repeat "━" (max 0 gap)) " ") muted]
         [right (if (or interrupted? (#{:read-only :full} mode)) warning muted)] [id normal])))

(defn render
  "The terminal reserves the final column. JLine indents secondary lines by two."
  [view width height]
  (when (and view (>= width 20) (>= height 5))
    {:header (top (- width 2) view)
     :footer (bottom (- width 2) view)
     :working (when-let [activity (:activity view)]
                (row (:color? view) [(fit (safe activity) (- width 2)) (if (:paused? view) warning accent)]))}))
