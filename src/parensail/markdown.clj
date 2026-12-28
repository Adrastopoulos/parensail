(ns parensail.markdown
  "Markdown for inline scrollback. Layout works on JLine attributed strings, so
  every width is in terminal columns and only render writes escape codes."
  (:require [clojure.string :as str]
            [parensail.highlight :as highlight]
            [parensail.theme :as theme])
  (:import [java.text BreakIterator]
           [java.util Locale]
           [org.commonmark.ext.gfm.strikethrough Strikethrough StrikethroughExtension]
           [org.commonmark.ext.gfm.tables TableBlock TableCell TableCell$Alignment TablesExtension]
           [org.commonmark.node BlockQuote Code Emphasis FencedCodeBlock HardLineBreak Heading HtmlBlock
            HtmlInline Image IndentedCodeBlock Link LinkReferenceDefinition ListBlock ListItem Node
            OrderedList Paragraph SoftLineBreak SourceSpan StrongEmphasis Text ThematicBreak]
           [org.commonmark.parser IncludeSourceSpans Parser]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle WCWidth]))

(def ^:private ^Parser parser
  (-> (Parser/builder)
      (.extensions [(TablesExtension/create)
                    ;; A single tilde is a home directory or "about", not a deletion.
                    (-> (StrikethroughExtension/builder) (.requireTwoTildes true) .build)])
      (.includeSourceSpans IncludeSourceSpans/BLOCKS_AND_INLINES)
      (.maxOpenBlockParsers 32)
      (.maxInlineNesting 32)
      .build))

(def ^:private ^AttributedStyle plain AttributedStyle/DEFAULT)
(def ^:private ^AttributedString blank AttributedString/EMPTY)

(defn- children [^Node node]
  (take-while some? (iterate #(.getNext ^Node %) (.getFirstChild node))))

(defn- safe
  "Entities decode to any character, so filter parsed text rather than the source.
  Controls, bidi overrides, and invisible characters become visible."
  [text]
  (str/replace (str text)
               #"[\p{Cc}\p{Cs}&&[^\n\t]]|[\u00ad\u061c\u200b\u200e\u200f\u2028-\u202e\u2060-\u206f\ufeff\ufff9-\ufffb\x{e0000}-\x{e007f}]"
               "�"))

(defn- styled
  (^AttributedString [text] (styled text plain))
  (^AttributedString [text ^AttributedStyle style]
   (-> (AttributedStringBuilder.) (.tabs 4) (.append ^CharSequence (safe text) style) .toAttributedString)))

(defn- spaces [size]
  (styled (str/join (repeat size " "))))

(defn- join ^AttributedString [& parts]
  (let [out (AttributedStringBuilder.)]
    (doseq [part parts] (.append out ^AttributedString part))
    (.toAttributedString out)))

(defn- columns ^long [^AttributedString s]
  (.columnLength s))

(defn- trim-end ^AttributedString [^AttributedString s]
  (loop [end (.length s)]
    (if (and (pos? end) (Character/isWhitespace (.charAt s (dec end))))
      (recur (dec end))
      (.subSequence s 0 end))))

(defn- slice
  "Split at newlines, and wherever a grapheme would pass width."
  [^AttributedString s width]
  (if (zero? (.length s)) [blank] (vec (.columnSplitLength s (int width)))))

(defn- wide? [code-point]
  (= 2 (WCWidth/wcwidth code-point)))

(defn- words
  "Split after spaces and beside wide characters. Paths, flags, and URLs stay whole."
  [^AttributedString s]
  (let [text (str s)
        breaks (doto (BreakIterator/getLineInstance Locale/ROOT) (.setText text))]
    (loop [start 0 out []]
      (let [end (.next breaks)]
        (cond
          (= end BreakIterator/DONE) (cond-> out (< start (.length s)) (conj (.subSequence s start (.length s))))
          ;; Indentation belongs to the first word.
          (str/blank? (subs text start end)) (recur start out)
          (or (Character/isWhitespace (.charAt text (dec end)))
              (wide? (.codePointBefore text end))
              (and (< end (count text)) (wide? (.codePointAt text end))))
          (recur end (conj out (.subSequence s start end)))
          :else (recur start out))))))

(defn- fill [^AttributedString line width]
  (loop [[word & more] (mapcat #(if (<= (columns (trim-end %)) width) [%] (slice % width)) (words line))
         current [] used 0 out []]
    (cond
      (nil? word) (conj out (trim-end (apply join current)))
      (or (empty? current) (<= (+ used (columns (trim-end word))) width))
      (recur more (conj current word) (+ used (columns word)) out)
      :else (recur more [word] (columns word) (conj out (trim-end (apply join current)))))))

(defn- wrap [text width]
  (into [] (mapcat #(fill % width)) (slice text Integer/MAX_VALUE)))

(defn literal-lines [source width]
  ;; An approval must not lose spaces or indentation at soft word boundaries.
  (mapv str (slice (styled source) (max 1 width))))

(defn text-lines [source width]
  (mapv str (wrap (styled source) (max 1 width))))

(defn- beside
  "Set lines beside a marker, or below it when that would leave no room to read."
  [marker hang width render]
  (let [room (- width (columns marker))]
    (if (< room 8)
      (into (if (str/blank? (str marker)) [] (slice (trim-end marker) width)) (render width))
      (let [[line & more] (render room)]
        (into [(join marker (or line blank))] (map #(join hang %)) more)))))

(defn- target [url title]
  (str url (when-not (str/blank? title) (str " \"" title "\""))))

(defn- append! [^AttributedStringBuilder out node ^AttributedStyle style theme]
  (let [put! (fn [text ^AttributedStyle style] (.append out ^CharSequence (safe text) style))
        nest! (fn [style] (run! #(append! out % style theme) (children node)))
        muted (theme/over style theme :muted)]
    (condp instance? node
      Text (put! (.getLiteral ^Text node) style)
      Code (let [code (.getLiteral ^Code node)]
             (put! (if theme code (str "`" code "`")) (theme/over style theme :code)))
      HtmlInline (put! (.getLiteral ^HtmlInline node) style)
      ;; Models break lines on purpose; joining them hides structure.
      SoftLineBreak (put! "\n" style)
      HardLineBreak (put! "\n" style)
      Emphasis (nest! (.italic style))
      StrongEmphasis (nest! (.bold (theme/over style theme :strong)))
      Strikethrough (if theme
                      (nest! (.crossedOut muted))
                      (do (put! "~~" style) (nest! style) (put! "~~" style)))
      Link (let [url (target (.getDestination ^Link node) (.getTitle ^Link node))
                 start (.length out)]
             (nest! (.underline style))
             (let [text (str (.subSequence out start (.length out)))]
               (when-not (or (= text url) (= (str "mailto:" text) url))
                 (put! (str " (" url ")") muted))))
      Image (do (put! "Image: " muted)
                (nest! style)
                (put! (str " (" (target (.getDestination ^Image node) (.getTitle ^Image node)) ")") muted))
      (nest! style))))

(defn- inline ^AttributedString [node style theme]
  (let [out (-> (AttributedStringBuilder.) (.tabs 4))]
    (run! #(append! out % style theme) (children node))
    (.toAttributedString out)))

(defn- diff-line [theme line]
  (styled line (theme/style theme (case (first line) \+ :good \- :bad \@ :code nil))))

(defn- code-line [theme render text width]
  (let [text (str (styled text))
        ^AttributedString line (render text)
        indent (re-find #"^ *" text)
        indent (if (< (* 2 (count indent)) width) indent "")]
    (beside (styled (str "  " indent)) (join (styled "↳ " (theme/style theme :dim)) (styled indent)) width
            #(wrap (.subSequence line (count indent) (.length line)) %))))

(defn- code [{:keys [theme slack]} literal language width]
  (let [render (if (#{"diff" "patch"} language)
                 #(diff-line theme %)
                 (let [language (highlight/language language)] #(highlight/line theme language %)))
        width (+ width slack)
        literal (str/replace literal #"\n\z" "")]
    (when (seq literal)
      (into [] (mapcat #(code-line theme render % width)) (str/split literal #"\n" -1)))))

(defn- fenced [{:keys [theme] :as env} ^FencedCodeBlock node width]
  (let [info (str/trim (str (.getInfo node)))
        language (str/lower-case (first (str/split info #"\s+")))]
    (into (if (#{"" "text" "txt" "plain" "plaintext"} (str/lower-case info)) [] (wrap (styled info (theme/style theme :dim)) width))
          (code env (.getLiteral node) language width))))

(defn- pad [line width alignment]
  (let [gap (- width (columns line))
        left (condp = alignment
               TableCell$Alignment/RIGHT gap
               TableCell$Alignment/CENTER (quot gap 2)
               0)]
    (join (spaces left) line (spaces (- gap left)))))

(defn- allot
  "Column widths that fit, giving short columns their natural width and long ones
  an equal cap. Nil when a column would be too narrow to read."
  [rows room]
  (let [measure (fn [width] (apply mapv (fn [& cells] (transduce (map width) max 1 cells)) rows))
        natural (measure columns)
        least (measure #(transduce (map (comp columns trim-end)) max 20 (words %)))]
    (some (fn [cap]
            (let [widths (mapv #(min %1 (max %2 cap)) natural least)]
              (when (<= (reduce + widths) room) widths)))
          (range room 0 -1))))

(defn- grid [theme [head & body] alignments widths]
  (let [lay #(mapv wrap % widths)
        rows (map lay body)
        draw (fn [cells]
               (for [i (range (apply max (map count cells)))]
                 (apply join (interpose (spaces 2)
                                        (map #(pad (nth %1 i blank) %2 %3) cells widths alignments)))))
        ;; The first cell marks where a row starts, unless it wraps or is empty.
        unclear? (and (some #(some next %) rows)
                      (some (fn [[[line & more]]] (or more (zero? (columns line)))) rows))]
    (-> (vec (draw (lay head)))
        (conj (styled (str/join (repeat (+ (reduce + widths) (* 2 (dec (count widths)))) "─")) (theme/style theme :dim)))
        (into (if unclear? (comp (map draw) (interpose [blank]) cat) (mapcat draw)) rows))))

(defn- records
  "Rows as short paragraphs. Two columns need their headings only once."
  [theme [head & body] width]
  (let [muted (theme/style theme :muted)
        labels (when (> (count head) 2) (map #(styled (str % ": ") muted) (rest head)))
        heading (if (and labels body) (take 1 head) head)
        field (fn [label value]
                (when (pos? (columns value))
                  (beside (spaces 2) (spaces 2) width #(wrap (join label value) %))))]
    (into (wrap (styled (str/join " / " heading) muted) width)
          (mapcat (fn [[title & values]]
                    (-> [blank]
                        (into (when (pos? (columns title)) (wrap title width)))
                        (into cat (map field (or labels (repeat blank)) values)))))
          body)))

(defn- surplus
  "Text of the cells beyond the last heading, which the parser drops. An unescaped
  pipe in code causes them."
  [source row]
  (let [end (fn [^SourceSpan span] (+ (.getInputIndex span) (.getLength span)))
        ^SourceSpan line (first (.getSourceSpans ^Node row))
        ;; Empty cells have no span, so the tail starts after the last cell with text.
        cell (last (mapcat #(.getSourceSpans ^Node %) (children row)))
        tail (subs source (if cell (end cell) (.getInputIndex line)) (end line))]
    (when (re-find #"[^|\s]" tail)
      (str " " (str/replace (str/trim tail) #"\s*\|$" "")))))

(defn- table [{:keys [source theme slack]} node width]
  (let [width (+ width slack)
        rows (mapcat children (children node))
        cells (for [row rows]
                (let [line (mapv #(inline % (theme/style theme (when (.isHeader ^TableCell %) :muted)) theme)
                                 (children row))]
                  (if-let [extra (surplus source row)]
                    (conj (pop line) (join (peek line) (styled extra)))
                    line)))
        alignments (map #(.getAlignment ^TableCell %) (children (first rows)))]
    (if-let [widths (allot cells (- width (* 2 (dec (count alignments)))))]
      (grid theme cells alignments widths)
      (records theme cells width))))

(declare blocks)

(defn- labels [node size]
  (cond
    (instance? OrderedList node)
    (let [start (.getMarkerStartNumber ^OrderedList node)
          numbers (mapv #(str (+ start %) (.getMarkerDelimiter ^OrderedList node) " ") (range size))]
      (map #(join (spaces (- (count (peek numbers)) (count %))) (styled %)) numbers))
    (instance? ListItem (.getParent ^Node node)) (repeat size (styled "◦ "))
    :else (repeat size (styled "• "))))

(defn- items [env ^ListBlock node width]
  (let [spaced? (not (.isTight node))
        nodes (children node)]
    (into [] (if spaced? (comp (interpose [blank]) cat) cat)
          (map (fn [item label]
                 (beside label (spaces (columns label)) width #(blocks env item % spaced?)))
               nodes (labels node (count nodes))))))

(defn- heading [^Heading node width theme]
  (let [level (.getLevel node)
        style (cond-> (.bold (theme/style theme :strong)) (= level 1) .underline (> level 2) .italic)
        title (inline node style theme)]
    (wrap (if theme title (join (styled (str (str/join (repeat level "#")) " ")) title)) width)))

(defn- reference [theme ^LinkReferenceDefinition node width]
  (wrap (styled (str "[" (.getLabel node) "]: " (target (.getDestination node) (.getTitle node))) (theme/style theme :muted))
        width))

(defn- block [{:keys [theme base] :as env} node width]
  (condp instance? node
    Paragraph (wrap (inline node base theme) width)
    Heading (heading node width theme)
    ListBlock (items env node width)
    BlockQuote (let [bar (styled "│ " (theme/style theme :accent))
                     env (assoc env :base (theme/style theme :muted))]
                 (beside bar bar width #(blocks env node % true)))
    FencedCodeBlock (fenced env node width)
    IndentedCodeBlock (code env (.getLiteral ^IndentedCodeBlock node) nil width)
    TableBlock (table env node width)
    HtmlBlock (wrap (styled (.getLiteral ^HtmlBlock node)) width)
    ThematicBreak [(styled (str/join (repeat (min width 40) "─")) (theme/style theme :dim))]
    ;; The text that uses a reference may already be in scrollback without its target.
    LinkReferenceDefinition (reference theme node width)))

(defn- blocks [env node width spaced?]
  (into [] (comp (map #(block env % width)) (if spaced? (interpose [blank]) identity) cat)
        (children node)))

(defn render
  "Format Markdown for a terminal of width columns, without a trailing newline.
  Tables and code can take up to wide columns. Styles never cross lines.
  Without a theme, the result has no escape codes."
  ([text width theme] (render text width theme width))
  ([text width theme wide]
   (->> (blocks {:source text :theme theme :base plain :slack (max 0 (- wide width))} (.parse parser text) (max 1 width) true)
        (map (comp (if theme theme/ansi str) trim-end))
        (str/join "\n"))))

(defn preview
  "Return up to 1200 UTF-16 units of complete Markdown blocks. Render :source
  normally and show a separate recall hint if :truncated?, even for no text."
  [source]
  (cond
    (str/blank? source) {:source "" :truncated? false}
    (<= (count source) 1200) {:source source :truncated? false}
    :else
    ;; Look ahead to confirm a boundary even when the next line is huge.
    ;; The final parsed block might still grow, so never include it.
    (let [limit (min 2400 (count source))
          sample (subs source 0 (if (Character/isHighSurrogate (.charAt ^String source (dec limit)))
                                  (dec limit) limit))
          blocks (children (.parse parser sample))
          ends (for [^Node block (butlast blocks)
                     :let [^SourceSpan span (last (.getSourceSpans block))]
                     :when span]
                 (+ (.getInputIndex span) (.getLength span)))
          end (or (last (take-while #(<= % 1200) ends)) 0)]
      {:source (subs source 0 end) :truncated? true})))

(defn boundary
  "Index where the last block of a growing text starts, counting only whole lines.
  Later input cannot change how the text before it renders."
  [^String text]
  (let [whole (subs text 0 (inc (.lastIndexOf text "\n")))
        ^Node node (.getLastChild (.parse parser whole))]
    (if-let [^SourceSpan span (when node (first (.getSourceSpans node)))]
      (inc (.lastIndexOf text "\n" (dec (.getInputIndex span))))
      0)))
