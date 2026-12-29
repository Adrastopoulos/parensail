(ns parensail.ui.draft
  "One visual layout for painting and vertical movement. JLine's buffer is
  indexed in code points; styled strings use UTF-16 and the terminal uses cells."
  (:import [org.jline.reader Buffer]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.utils AttributedString AttributedStringBuilder]))

(defn- highlight ^AttributedString [^LineReaderImpl input ^String value]
  (-> (AttributedStringBuilder.) (.tabs (int 4))
      (.append (.highlight (.getHighlighter input) input value)) .toAttributedString))

(defn- offset [^LineReaderImpl input index]
  (let [buf (.getBuffer input)
        s (str buf)]
    (if-not (re-find #"[\p{Cc}&&[^\n]]" s)
      (.codePointCount s 0 index)
      ;; Tabs and control characters can expand in the highlighter. Locate
      ;; the last source boundary at or before the target, not inside a tab.
      (loop [lo 0 hi (.length buf)]
        (if (= lo hi) lo
            (let [mid (quot (+ lo hi 1) 2)]
              (if (<= (.length (highlight input (.substring buf 0 mid))) index)
                (recur mid hi)
                (recur lo (dec mid)))))))))

(defn move! [^LineReaderImpl input {:keys [lines row col]} step]
  (when lines
    (let [target (+ row step)]
      (when (< -1 target (count lines))
        (let [^AttributedString line (nth lines target)
              terminal (.getTerminal input)
              ;; At a soft break the offset after the final glyph is the
              ;; first position of the next row, not part of this one.
              soft? (and (< target (dec (count lines))) (pos? (.length line))
                         (not= \newline (.charAt line (dec (.length line)))))
              stop (if soft? (min col (max 0 (dec (.columnLength line terminal)))) col)
              prefix (.columnSubSequence line terminal 0 stop)
              index (reduce + (.length prefix) (map count (take target lines)))]
          (.cursor (.getBuffer input) (int (offset input index)))
          true)))))

(defn layout [^LineReaderImpl input width limit ^AttributedString prefix]
  (let [^Buffer buf (.getBuffer input)
        terminal (.getTerminal input)
        indent (.columnLength prefix)
        room (max 1 (- width indent))
        split #(.columnSplitLength (highlight input %) terminal (int room) true true)
        lines (split (str buf))
        before (if (= (.cursor buf) (.length buf)) lines (split (.upToCursor buf)))
        i (dec (count before))
        ^AttributedString last-line (nth before i)
        ;; If the next character wrapped, the insertion point is in front of
        ;; that character. A hard break is still part of its preceding line.
        wrap? (and (< i (dec (count lines))) (= (.length last-line) (count (nth lines i))))
        row (if wrap? (inc i) i)
        col (if wrap? 0 (.columnLength last-line terminal))
        start (max 0 (min (- (count lines) limit) (- row (quot limit 2))))
        end (min (count lines) (+ start limit))
        pad (when (> end 1) (AttributedString. (.repeat " " indent)))]
    {:rows (mapv (fn [i]
                   (-> (AttributedStringBuilder.)
                       (.append ^AttributedString (if (zero? i) prefix pad))
                       (.append ^AttributedString (nth lines i)) .toAttributedString))
                 (range start end))
     :y (- row start) :x (+ indent col)
     :caret (when (> (count lines) 1) {:lines lines :row row :col col})}))
