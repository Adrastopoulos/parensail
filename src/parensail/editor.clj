(ns parensail.editor
  "JLine owns the editable buffer. Suggestions are a decoration, never input."
  (:require [clojure.string :as str])
  (:import [org.jline.keymap KeyMap]
           [org.jline.reader Highlighter LineReader LineReader$Option LineReaderBuilder Reference Widget]
           [org.jline.reader.impl DefaultHighlighter]
           [org.jline.terminal Terminal]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(defn- choices [suggest line]
  (when (or (str/starts-with? line "/") (str/includes? line "@"))
    (->> (suggest line)
         (filter (fn [[value]] (and (string? value) (not (re-find #"[\p{C}]" value)))))
         vec)))

(defn- selection [selected line]
  (when (= line (:line @selected)) (:index @selected)))

(defn- row [width [value desc]]
  (let [label (if (and desc (< (count value) (- width 8)))
                (str (format "%-15s" value) " " (str/replace desc #"[\p{C}\t]" " ")) value)
        s (AttributedString. ^String label)]
    (if (> (.columnLength s) width)
      (str (.columnSubSequence s 0 (dec width)) "…")
      label)))

(defn- decorate [^Terminal terminal suggest selected]
  (let [base (DefaultHighlighter.)
        accent (if (System/getenv "NO_COLOR") AttributedStyle/DEFAULT
                   (.foreground (.bold AttributedStyle/DEFAULT) AttributedStyle/CYAN))]
    (reify Highlighter
      (highlight [_ reader line]
        (let [source (.highlight base reader line)
              buf (.getBuffer reader)
              options (when (and (.isReading reader) (= (.cursor buf) (.length buf)))
                        (choices suggest line))]
          (if (empty? options)
            source
            (let [max-rows (max 1 (min 6 (- (.getHeight terminal) 5)))
                  width (max 2 (- (.getWidth terminal) 6))
                  index (mod (or (selection selected line) 0) (count options))
                  start (max 0 (min (- index 2) (- (count options) max-rows)))
                  out (doto (AttributedStringBuilder.) (.append source))]
              (doseq [i (range start (min (count options) (+ start max-rows)))]
                (.append out "\n")
                (.append out (str (if (= index i) "› " "  ") (row width (nth options i)))
                         (if (= index i) accent AttributedStyle/DEFAULT)))
              (.toAttributedString out))))))))

(defn- bind! [^KeyMap keys sequences f]
  (.bind keys (reify Widget (apply [_] (f) true)) ^Iterable sequences))

(defn- navigation! [^LineReader reader ^KeyMap keys suggest selected]
  (let [buf (.getBuffer reader)
        options #(when (= (.length buf) (.cursor buf)) (choices suggest (str buf)))
        insert! (fn [items]
                  (let [line (str buf)
                        prefix (subs line 0 (inc (max (.lastIndexOf line " ") (.lastIndexOf line "\n"))))
                        idx (mod (or (selection selected line) 0) (count items))]
                    (.clear buf)
                    (.write buf (str prefix (first (nth items idx)) " "))
                    (vreset! selected nil)))]
    (doseq [[key step default] [["A" -1 LineReader/UP_LINE_OR_HISTORY]
                                ["B" 1 LineReader/DOWN_LINE_OR_HISTORY]]]
      (bind! keys [(str "\033[" key) (str "\033O" key)]
             #(if-let [items (seq (options))]
                (let [line (str buf)]
                  (vreset! selected {:line line :index (mod (+ (or (selection selected line) 0) step)
                                                            (count items))}))
                (.callWidget reader default))))
    (bind! keys ["\t"] #(when-let [items (seq (options))] (insert! items)))
    (bind! keys ["\r"] #(let [line (str buf)
                              pick? (and (selection selected line) (seq (options)))]
                          (when pick? (insert! pick?))
                          (vreset! selected nil)
                            ;; Choosing a file inserts it; it must not send a partial task.
                          (when (or (not pick?) (str/starts-with? line "/"))
                            (.callWidget reader LineReader/ACCEPT_LINE))))
    (.put (.getWidgets reader) LineReader/CALLBACK_FINISH
          (reify Widget (apply [_] (.setRightPrompt ^org.jline.reader.impl.LineReaderImpl reader "") true)))
    (.put (.getWidgets reader) LineReader/CALLBACK_INIT
          (reify Widget (apply [_] (vreset! selected nil) true)))))

(defn create [terminal suggest decide! shortcut!]
  (let [selected (volatile! nil)
        reader (-> (LineReaderBuilder/builder)
                   (.terminal terminal)
                   (.appName "Parensail")
                   (.highlighter (decorate terminal suggest selected))
                   (.option LineReader$Option/DISABLE_EVENT_EXPANSION true)
                   (.option LineReader$Option/ERASE_LINE_ON_FINISH true)
                   (.option LineReader$Option/HISTORY_REDUCE_BLANKS false)
                   (.option LineReader$Option/HISTORY_IGNORE_SPACE false)
                   (.option LineReader$Option/BRACKETED_PASTE true)
                   (.variable LineReader/SECONDARY_PROMPT_PATTERN "  ")
                   (.variable LineReader/BELL_STYLE "none")
                   .build)
        ^KeyMap keys (.get (.getKeyMaps reader) LineReader/MAIN)]
    (navigation! reader keys suggest selected)
    (doseq [[key action] {"C" LineReader/FORWARD_CHAR "D" LineReader/BACKWARD_CHAR}]
      (.bind keys (Reference. action) ^Iterable [(str "\033[" key) (str "\033O" key)]))
    (bind! keys ["\033\r" "\033\n" "\033[13;2u" "\033[27;2;13~" "\n"]
           #(.write (.getBuffer reader) "\n"))
    ;; A pasted string is inserted as text by JLine, never interpreted as a chord.
    (doseq [[key choice] {"y" true "n" false "a" :session}]
      (bind! keys [(str "\033" key)] #(decide! choice)))
    (bind! keys ["\017"] #(shortcut! :last))
    (bind! keys ["\024"] #(shortcut! :trace))
    reader))
