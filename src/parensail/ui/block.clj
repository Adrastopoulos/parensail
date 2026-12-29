(ns parensail.ui.block
  "Lays out one part of the conversation. A block is data, so it can be laid out
  again when the width or the colors of the terminal change."
  (:require [clojure.string :as str]
            [parensail.ui.highlight :as highlight]
            [parensail.ui.markdown :as markdown]
            [parensail.ui.theme :as theme])
  (:import [org.jline.utils AttributedString]))

(defn gutter
  "Columns at the left of a kind of block that are not part of its text."
  [kind]
  (case kind
    (:user :reply :continuation :markdown :note :summary) 2
    :panel 4
    0))

(defn- group [kind]
  (case kind
    (:step :change :failure) :work
    (:styled :note) :plain
    nil))

(defn apart?
  "Whether a blank row separates a block from the previous one. Steps with their
  changes, and lines of plain output, stay together."
  [previous kind]
  (boolean (and previous (or (nil? (group kind)) (not= (group kind) (group previous))))))

(defn- visible [text]
  (str/replace text #"[\p{Cc}\u202a-\u202e\u2066-\u2069]" "�"))

(defn- one-line [text]
  (visible (str/trim (str/replace (str text) #"\s+" " "))))

(defn- split [^AttributedString text width]
  (vec (.columnSplitLength text (int (max 1 width)))))

(defn- indented [theme width text]
  (map #(theme/line theme ["  "] [%]) (split (AttributedString/fromAnsi ^String text (int 4)) (- width 2))))

(defn- reply [theme width text]
  (let [room (max 1 (- width 2))]
    (indented theme width (markdown/render text room theme))))

(defn- prompt [theme width text]
  ;; A shade shows where each turn starts. Without one, the bar must do.
  (let [shaded? (and theme (not= (:band theme) (:text theme)))
        band #(if shaded? (theme/fill theme :band % width) %)
        rows (for [line (markdown/text-lines text (max 1 (- width 2)))]
               (band (theme/line theme ["▌ " :accent] [line (when shaded? :bright)])))]
    (if shaded?
      (concat [(band AttributedString/EMPTY)] rows [(band AttributedString/EMPTY)])
      rows)))

(def ^:private marks {:running "▸" :good "✓" :bad "✗" :stopped "–" :open "·"})

(defn- muted-lines [theme width lines]
  (for [line lines]
    (theme/line theme ["    "] [(theme/clip (one-line line) (max 1 (- width 4))) :muted])))

(defn- step [theme width {:keys [mark title detail note lines]}]
  (let [note (theme/clip (str note) (quot width 2))
        room (max 1 (- width 4 (if (seq note) (+ 2 (theme/columns note)) 0)))
        title (theme/clip (one-line title) room)
        left (- room (theme/columns title) 2)
        detail (when (and detail (>= left 8)) (theme/clip (one-line detail) left))
        used (+ (theme/columns title) (if detail (+ 2 (theme/columns detail)) 0))]
    (cons
     (theme/line theme ["  "] [(marks mark) ({:good :good :bad :bad :open :accent :running :accent} mark :dim)] [" "] [title]
                 [(when detail "  ")] [detail (if (= mark :bad) :muted :dim)]
                 [(when (seq note) (.repeat " " (int (+ 2 (- room used)))))] [note :dim])
     (muted-lines theme width lines))))

(defn- change [theme width {:keys [path line added removed hunks bare?] :as event}]
  (let [language (highlight/language path)
        hunks (or hunks [event])
        rows (for [{:keys [line old-line before after]} hunks
                   [lines start sign ink ground] [[before (or old-line line) "−" :bad :removed]
                                                  [after line "+" :good :added]]
                   [i code] (map-indexed vector (highlight/lines theme language (map #(visible (str/replace % "\t" "  ")) (take 3 lines))))]
               {:number (str (+ start i)) :sign sign :ink ink :ground ground :code code})
        digits (transduce (map (comp count :number)) max 1 rows)
        room (max 1 (- width 8 digits))
        hidden (- (+ added removed) (count rows))]
    (concat
     (when-not bare?
       (let [counts (str "  +" added " −" removed)]
         [(theme/line theme ["    "] [(theme/clip (str (one-line path) ":" line) (max 1 (- width 4 (count counts)))) :muted]
                      [counts :dim])]))
     (for [{:keys [number sign ink ground code]} rows
           :let [row (theme/line theme [(str " " (.repeat " " (- digits (count number))) number " ") :dim] [sign ink] [" "]
                                 [(theme/clip-row code room)])]]
       (theme/line theme ["    "] [(theme/fill theme ground row (max 1 (- width 4)))]))
     (when (pos? hidden)
       [(theme/line theme [(str "    … " hidden " more " (if (= 1 hidden) "line" "lines")) :dim])]))))

(defn- failure
  "A command that failed inside a step, or one that its step dealt with."
  [theme width {:keys [command exit lines handled?]}]
  (step theme width (if handled?
                      {:mark :open :title command :note (str "exit " exit)}
                      {:mark :bad :title command :note (str "exit " exit) :lines lines})))

(defn- output
  "Plain output. The rest of a long line stays below its start."
  [theme width text]
  (mapcat (fn [^AttributedString line]
            (let [indent (count (re-find #"^ *" (str line)))]
              (if (or (<= (.columnLength line) width) (> (* 2 indent) width))
                (split line width)
                (map #(theme/line theme [(.repeat " " indent)] [%])
                     (split (.subSequence line indent (.length line)) (- width indent))))))
          (split (AttributedString/fromAnsi ^String text (int 4)) Integer/MAX_VALUE)))

(defn rows
  "The rows of a block. Each one fits in width columns."
  [kind body width theme]
  (mapv (fn [^AttributedString row]
          ;; Fixed parts, such as line numbers, can be too much for a tiny terminal.
          (if (> (.columnLength row) width) (.columnSubSequence row 0 (int width)) row))
        (case kind
          :user (prompt theme width body)
          (:reply :continuation :markdown) (reply theme width body)
          :step (step theme width body)
          :change (change theme width body)
          :failure (failure theme width body)
          (:note :summary) (indented theme width (theme/paint theme :dim body))
          (output theme width body))))
