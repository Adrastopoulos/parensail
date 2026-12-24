(ns parensail.editor
  "JLine owns the editable buffer. Suggestions are a decoration, never input."
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.draft :as draft]
            [parensail.mention :as mention])
  (:import [org.jline.keymap KeyMap]
           [org.jline.reader Highlighter LineReader LineReader$Option Reference Widget]
           [org.jline.reader.impl DefaultHighlighter LineReaderImpl]
           [org.jline.reader.impl.history DefaultHistory]
           [org.jline.terminal MouseEvent$Button Terminal]
           [org.jline.terminal.impl MouseSupport]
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

(defn- row [width [value desc options]]
  (let [value (or (:label options) value)
        label (if (and (seq desc) (< (count value) (- width 8)))
                (str (format "%-15s" value) " " (str/replace desc #"[\p{C}\t]" " ")) value)
        s (AttributedString. ^String label)]
    (if (> (.columnLength s) width)
      (str (.columnSubSequence s 0 (dec width)) "…")
      label)))

(defn- menu [^Terminal terminal suggest selected ^LineReader reader]
  (let [buf (.getBuffer reader)]
    (when (and (= (.cursor buf) (.length buf)) (pos? (.length buf)))
      (let [line (str buf)
            options (choices suggest line)]
        (when (seq options)
          (let [limit (max 1 (min 6 (- (.getHeight terminal) 6)))
                width (max 2 (- (.getWidth terminal) 6))
                index (mod (or (selection selected line options) 0) (count options))
                start (max 0 (min (- index 2) (- (count options) limit)))
                plain AttributedStyle/DEFAULT
                accent (if (System/getenv "NO_COLOR") plain (.foreground (.bold plain) AttributedStyle/CYAN))]
            (mapv (fn [i]
                    (AttributedString. (str (if (= index i) "› " "  ") (row width (nth options i)))
                                       ^AttributedStyle (if (= index i) accent plain)))
                  (range start (min (count options) (+ start limit))))))))))

(defn- decorate [options]
  (let [base (DefaultHighlighter.)]
    (reify Highlighter
      (highlight [_ reader line]
        (let [source (.highlight base reader line)]
          (if-let [rows (when (.isReading reader) (options reader))]
            (let [out (doto (AttributedStringBuilder.) (.append source))]
              (doseq [^AttributedString row rows] (.append out "\n") (.append out row))
              (.toAttributedString out))
            source))))))

(defn- bind! [^KeyMap keys sequences f]
  (.bind keys (reify Widget (apply [_] (f) true)) ^Iterable sequences))

(defn- escape! [^LineReaderImpl reader ^KeyMap keys dismiss!]
  ;; The incremental search widget pushes its terminator back onto JLine's
  ;; input stack. Consume only that Escape, not a subsequent stop gesture.
  (let [widgets (.getWidgets reader)
        ignore (reify Widget (apply [_] true))]
    (doseq [id [LineReader/HISTORY_INCREMENTAL_SEARCH_BACKWARD LineReader/HISTORY_INCREMENTAL_SEARCH_FORWARD]
            :let [^Widget search (.get widgets id)]]
      (.put widgets id
            (reify Widget
              (apply [_]
                (let [matched? (.apply search)]
                  (when (= "\033" (.getLastBinding reader)) (.readCharacter reader))
                  matched?)))))
    ;; Without a binding, an unrecognized Meta chord falls back to Escape
    ;; and replays its suffix. Never let a typo cancel or submit work.
    (doseq [c (map char (range 32 127)) :when (not (#{\[ \O} c))]
      (.bindIfNotBound keys ignore (str "\033" c)))
    (bind! keys ["\033"] dismiss!)))

(defn- navigation! [^LineReader reader ^KeyMap keys suggest selected shortcut! caret]
  (let [buf (.getBuffer reader)
        options #(when (= (.length buf) (.cursor buf)) (choices suggest (str buf)))
        choice (fn [line]
                 (when-let [items (seq (options))]
                   (if (= line (:line @selected))
                     (when-let [i (selection selected line items)] (nth items i))
                     (first items))))
        insert! (fn [line [value _ opts]]
                  (let [span (mention/active line)
                        prefix (cond
                                 (:replace-argument? opts) (str (first (commands/parse line)) " ")
                                 span (subs line 0 (:start span))
                                 :else (subs line 0 (inc (max (.lastIndexOf line " ") (.lastIndexOf line "\n")))))]
                    (.clear buf)
                    (.write buf (str prefix value (when-not (:directory? opts) " ")))))]
    (doseq [[key step action default] [["A" -1 :older LineReader/UP_LINE_OR_HISTORY]
                                       ["B" 1 :newer LineReader/DOWN_LINE_OR_HISTORY]]]
      (bind! keys [(str "\033[" key) (str "\033O" key)]
             #(when-not (true? (shortcut! action))
                (if-let [items (seq (options))]
                  (let [line (str buf)
                        index (mod (+ (or (selection selected line items) 0) step) (count items))]
                    (vreset! selected {:line line :index index :value (first (nth items index))}))
                  (when-not (and caret (draft/move! reader @caret step))
                    (.callWidget reader default))))))
    (bind! keys ["\033[5~"] #(shortcut! :back))
    (bind! keys ["\033[6~"] #(shortcut! :forward))
    (bind! keys ["\t"] #(let [line (str buf)]
                          (when-let [item (choice line)] (insert! line item))
                          (vreset! selected nil)))
    (escape! reader keys #(if (seq (options))
                            (vreset! selected {:dismissed (str buf)})
                            ;; Never merge separate instructions or overwrite a
                            ;; draft. Submitted inputs also remain in history.
                            (let [unsent (shortcut! :escape)]
                              (when (and (string? unsent) (zero? (.length buf)))
                                (.write buf ^String unsent)))))
    (bind! keys ["\033[1;3A" "\033\033[A" "\033\033OA"]
           #(when (zero? (.length buf))
              (let [message (shortcut! :dequeue)]
                (when (string? message) (.write buf ^String message)))))
    (bind! keys ["\021" "\033[13;5u" "\033[27;5;13~"]
           #(let [line (str buf)]
              (when (and (not (str/blank? line)) (nil? (first (commands/parse line)))
                         (true? (shortcut! :chat?)))
                (.clear buf)
                (.write buf (str "/queue " line))
                (.callWidget reader LineReader/ACCEPT_LINE))))
    (bind! keys ["\r"] #(when-not (true? (shortcut! :accept))
                          (let [line (str buf)
                                chosen? (= line (:line @selected))
                                command? (re-matches #"/\S*" line)
                                [value _ opts :as item] (when (or chosen? command?) (choice line))
                                ;; An implicit match completes the name, never runs a
                                ;; partial /exit, /stop or approval. Leave space for
                                ;; required arguments even on an explicit selection.
                                fill? (and command? item (or (:required? opts) (and (not chosen?) (not= line value))))]
                            (when (and item (or chosen? fill?)) (insert! line item))
                            (vreset! selected nil)
                            ;; A refreshed-away selection must not submit the draft.
                            (when-not (or fill? (and chosen? (or (not item) (mention/active line))))
                              (.callWidget reader LineReader/ACCEPT_LINE)))))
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

(defn- screen-keys! [^LineReaderImpl reader keys shortcut! point! finding?]
  (bind! keys ["\006"] #(shortcut! :search))
  (bind! keys ["\033c"] #(shortcut! :copy))
  (bind! keys ["\014"] #(shortcut! :repaint))
  (bind! keys ["\033[1;5B" "\033[1;5F"] #(shortcut! :live))
  (bind! keys ["\003"] #(if @finding? (shortcut! :interrupt) (.callWidget reader LineReader/SEND_BREAK)))
  (bind! keys (vec (MouseSupport/keys (.getTerminal reader)))
         #(let [event (.readMouseEvent reader)
                button (.getButton event)]
            (cond
              (= button MouseEvent$Button/WheelUp) (shortcut! :up)
              (= button MouseEvent$Button/WheelDown) (shortcut! :down)
              (= button MouseEvent$Button/Button1) (point! event)))))

(defn create [^Terminal terminal suggest decide! shortcut! {:keys [screen draw! point!]}]
  (let [selected (volatile! nil)
        finding? (:draft screen)
        visible (fn [line]
                  (when-not (or (and finding? @finding?) (= (:dismissed @selected) line))
                    (when (:dismissed @selected) (vreset! selected nil))
                    (suggest line)))
        options (partial menu terminal visible selected)
        ^LineReaderImpl reader
        (if screen
          ;; JLine calls redisplay while holding its reader lock, also for
          ;; incremental history search. Don't paint the erased draft between
          ;; reads. Its normal cleanup still restores paste/keypad/mouse modes.
          (proxy [LineReaderImpl] [terminal "Parensail"]
            (redisplay
              ([] (draw! (options this)) true)
              ([flush?] (when flush? (draw! (options this))))))
          (doto (LineReaderImpl. terminal "Parensail") (.setHighlighter (decorate options))))
        ^KeyMap keys (.get (.getKeyMaps reader) LineReader/MAIN)]
    (doto reader
      (.setOpt LineReader$Option/DISABLE_EVENT_EXPANSION)
      (.setOpt LineReader$Option/ERASE_LINE_ON_FINISH)
      (.unsetOpt LineReader$Option/HISTORY_REDUCE_BLANKS)
      (.unsetOpt LineReader$Option/HISTORY_IGNORE_SPACE)
      (.setOpt LineReader$Option/BRACKETED_PASTE)
      (.setVariable LineReader/SECONDARY_PROMPT_PATTERN "  ")
      (.setVariable LineReader/BELL_STYLE "none")
      (.setVariable LineReader/AMBIGUOUS_BINDING (int 100)))
    (navigation! reader keys visible selected shortcut! (:caret screen))
    (doseq [[key action] {"C" LineReader/FORWARD_CHAR "D" LineReader/BACKWARD_CHAR}]
      (.bind keys (Reference. action) ^Iterable [(str "\033[" key) (str "\033O" key)]))
    (bind! keys ["\033\r" "\033\n" "\033[13;2u" "\033[27;2;13~" "\n"]
           #(.write (.getBuffer reader) "\n"))
    ;; A pasted string is inserted as text by JLine, never interpreted as a chord.
    (doseq [[key choice] {"y" true "n" false "a" :session}]
      (bind! keys [(str "\033" key)] #(decide! choice)))
    (bind! keys ["\017"] #(shortcut! :inspect))
    (bind! keys ["\024"] #(shortcut! :trace))
    (bind! keys ["\033[Z"] #(shortcut! :effort))
    ;; Leave JLine's MOUSE option off: the terminal then selects text itself.
    ;; Opt-in reports start in screen/track!, with the drag events it lacks.
    (when screen (screen-keys! reader keys shortcut! point! finding?))
    reader))
