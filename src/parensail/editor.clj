(ns parensail.editor
  "JLine owns the editable buffer. Suggestions are a decoration, never input."
  (:require [clojure.string :as str]
            [parensail.commands :as commands])
  (:import [org.jline.keymap KeyMap]
           [org.jline.reader Highlighter LineReader LineReader$Option LineReaderBuilder Reference Widget]
           [org.jline.reader.impl DefaultHighlighter LineReaderImpl]
           [org.jline.reader.impl.history DefaultHistory]
           [org.jline.terminal Terminal]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(defn- choices [suggest line]
  (when (or (str/starts-with? line "/") (str/includes? line "@"))
    (->> (suggest line)
         (filter (fn [[value]] (and (string? value) (not (re-find #"[\p{C}]" value)))))
         vec)))

(defn- selection [selected line options]
  (let [{:keys [value index] :as choice} @selected]
    (when (= line (:line choice))
      (if value
        (first (keep-indexed (fn [i [id]] (when (= id value) i)) options))
        index))))

(defn- resume-query [line]
  (second (re-matches #"/resume[ \t]+(.*)" line)))

(defn- row [width [value desc] resume?]
  (let [value (if resume? (subs value 0 (min 8 (count value))) value)
        label (if (and desc (< (count value) (- width 8)))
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
                  index (mod (or (selection selected line options) 0) (count options))
                  resume? (resume-query line)
                  start (max 0 (min (- index 2) (- (count options) max-rows)))
                  out (doto (AttributedStringBuilder.) (.append source))]
              (doseq [i (range start (min (count options) (+ start max-rows)))]
                (.append out "\n")
                (.append out (str (if (= index i) "› " "  ") (row width (nth options i) resume?))
                         (if (= index i) accent AttributedStyle/DEFAULT)))
              (.toAttributedString out))))))))

(defn- bind! [^KeyMap keys sequences f]
  (.bind keys (reify Widget (apply [_] (f) true)) ^Iterable sequences))

(defn- navigation! [^LineReader reader ^KeyMap keys suggest selected]
  (let [buf (.getBuffer reader)
        options #(when (= (.length buf) (.cursor buf)) (choices suggest (str buf)))
        insert! (fn [items]
                  (let [line (str buf)
                        mention (commands/mention line)
                        prefix (cond
                                 (resume-query line) "/resume "
                                 mention (subs line 0 (:start mention))
                                 :else (subs line 0 (inc (max (.lastIndexOf line " ") (.lastIndexOf line "\n")))))
                        idx (if (= line (:line @selected)) (selection selected line items) 0)]
                    (when idx
                      (.clear buf)
                      (.write buf (str prefix (first (nth items idx)) " ")))
                    (vreset! selected nil)))]
    (doseq [[key step default] [["A" -1 LineReader/UP_LINE_OR_HISTORY]
                                ["B" 1 LineReader/DOWN_LINE_OR_HISTORY]]]
      (bind! keys [(str "\033[" key) (str "\033O" key)]
             #(if-let [items (seq (options))]
                (let [line (str buf)
                      index (mod (+ (or (selection selected line items) 0) step) (count items))]
                  (vreset! selected {:line line :index index
                                     :value (when (or (resume-query line) (commands/mention line))
                                              (first (nth items index)))}))
                (.callWidget reader default))))
    (bind! keys ["\t"] #(when-let [items (seq (options))] (insert! items)))
    (bind! keys ["\r"] #(let [line (str buf)
                              chosen? (= line (:line @selected))
                              items (when chosen? (seq (options)))
                              file? (and chosen? (commands/mention line))]
                          (when items (insert! items))
                          (vreset! selected nil)
                           ;; Even if the selected path disappeared, this Enter
                           ;; was for the picker, not for submitting the draft.
                          (when-not file? (.callWidget reader LineReader/ACCEPT_LINE))))
    (.put (.getWidgets reader) LineReader/CALLBACK_FINISH
          (reify Widget (apply [_] (.setRightPrompt ^org.jline.reader.impl.LineReaderImpl reader "") true)))
    (.put (.getWidgets reader) LineReader/CALLBACK_INIT
          (reify Widget (apply [_] (vreset! selected nil) true)))))

(defn restore-prompts! [^LineReaderImpl reader messages pending]
  ;; Keep JLine history in memory and scoped to the selected session. Never
  ;; turn tool output or a prompt from another client into a slash command.
  (let [history (DefaultHistory. reader)
        prompts (keep #(when (= "user" (:role %)) (:content %)) (rseq messages))]
    (doseq [line (reverse (take 500 (cond->> prompts pending (cons pending))))
            :when (and (not (str/blank? line)) (nil? (first (commands/parse line)))
                       (not (re-find #"[\p{Cc}&&[^\n\t]]|[\u202a-\u202e\u2066-\u2069]" line)))]
      (.add history ^String line))
    (.setHistory reader history)))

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
