(ns parensail.ui.editor
  "JLine owns the editable buffer. Suggestions are a decoration, never input."
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.draft :as draft]
            [parensail.ui.mention :as mention]
            [parensail.ui.theme :as theme])
  (:import [org.jline.keymap KeyMap]
           [org.jline.reader LineReader LineReader$Option Reference Widget]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.reader.impl.history DefaultHistory]
           [org.jline.terminal MouseEvent$Button Terminal Terminal$Signal]
           [org.jline.terminal.impl MouseSupport]
           [org.jline.utils AttributedString]))

(defn- choices [suggest line]
  (when (or (commands/form? line) (str/includes? line "@"))
    (->> (suggest line)
         (filter (fn [[value]] (and (string? value) (not (re-find #"[\p{C}]" value)))))
         vec)))

(defn- selection [selected line options]
  (let [{:keys [value index] :as choice} @selected]
    (when (= line (:line choice))
      (if value
        (first (keep-indexed (fn [i [id]] (when (= id value) i)) options))
        index))))

(defn- label [[value _ options]]
  (or (:label options) value))

(defn- row ^AttributedString [theme width column marked? [_ desc :as option]]
  (let [value (theme/clip (label option) width)
        gap (max 2 (- (+ 2 column) (theme/columns value)))
        room (- width (theme/columns value) gap)
        desc (when (and (seq desc) (>= room 6)) (theme/clip (str/replace desc #"[\p{C}\t]" " ") room))]
    (theme/line theme [(if marked? "❯ " "  ") :accent] [value (when marked? :strong)]
                [(when desc (.repeat " " (int gap)))] [desc :muted])))

(defn- menu [^Terminal terminal theme suggest selected ^LineReader reader]
  (let [buf (.getBuffer reader)]
    (when (and (= (.cursor buf) (.length buf)) (pos? (.length buf)))
      (let [line (str buf)
            options (choices suggest line)]
        (when (seq options)
          (let [limit (max 1 (min 6 (- (.getHeight terminal) 6)))
                width (max 2 (- (.getWidth terminal) 6))
                index (mod (or (selection selected line options) 0) (count options))
                start (max 0 (min (- index 2) (- (count options) limit)))
                shown (range start (min (count options) (+ start limit)))
                column (transduce (map #(theme/columns (label (nth options %)))) max 0 shown)]
            (mapv #(row theme width (min column 40) (= index %) (nth options %)) shown)))))))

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
        ;; A row of a function replaces the whole line, either to go on typing its
        ;; arguments or as a complete call. A file replaces only its mention.
        insert! (fn [line [value _ {:keys [open closed]}] call?]
                  (let [^String text (cond
                                       (and closed (or call? (not open))) closed
                                       open open
                                       :else (str (subs line 0 (:start (mention/active line))) value " "))]
                    (.clear buf)
                    (.write buf text)))]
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
                          (when-let [item (choice line)] (insert! line item false))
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
    (bind! keys ["\033[13;5u" "\033[27;5;13~"]
           #(let [line (str buf)]
              (when (and (or (str/blank? line) (= :message (first (commands/parse line))))
                         (true? (shortcut! [:send-now line])))
                (.clear buf))))
    (bind! keys ["\021"]
           #(let [line (str buf)]
              (when (and (not (str/blank? line)) (= :message (first (commands/parse line)))
                         (true? (shortcut! :chat?)))
                (.clear buf)
                (.write buf (str "(queue " (commands/quoted line) ")"))
                (.callWidget reader LineReader/ACCEPT_LINE))))
    (bind! keys ["\r"]
           #(let [line (str buf)
                  form? (commands/form? line)
                  arrow? (= line (:line @selected))
                  [_ _ {:keys [closed needs? exact? pick?]} :as item] (when (or form? arrow?) (choice line))]
              (cond
                (true? (shortcut! :accept)) nil

                item
                ;; An implicit match completes the name, never runs a partial
                ;; (exit), (stop) or approval. A list to pick from needs no arrow
                ;; key first. A required argument is still to be typed.
                (let [call? (boolean (and closed (not needs?)))]
                  (insert! line item call?)
                  (vreset! selected nil)
                  (when (and call? (or arrow? exact? pick?)) (.callWidget reader LineReader/ACCEPT_LINE)))

                ;; A refreshed-away selection must not submit the draft.
                arrow? (vreset! selected nil)
                (and form? (commands/unfinished? line)) (.write buf "\n")
                :else (.callWidget reader LineReader/ACCEPT_LINE))))
    (.put (.getWidgets reader) LineReader/CALLBACK_INIT
          (reify Widget (apply [_] (vreset! selected nil) true)))))

(defn restore-prompts! [^LineReaderImpl reader messages pending]
  ;; Keep JLine history in memory and scoped to the selected session. Never
  ;; turn tool output or a prompt from another client into code to run.
  (let [history (DefaultHistory. reader)
        prompts (keep #(when (= "user" (:role %)) (:content %)) (rseq messages))]
    (doseq [line (reverse (take 500 (cond->> prompts pending (cons pending))))
            :when (and (not (str/blank? line)) (= :message (first (commands/parse line)))
                       (not (re-find #"[\p{Cc}&&[^\n\t]]|[\u202a-\u202e\u2066-\u2069]" line)))]
      (.add history ^String line))
    (.setHistory reader history)))

(defn- backspace!
  "Backspace removes the label of an image as one character."
  [^LineReaderImpl reader]
  (let [widgets (.getWidgets reader)
        id LineReader/BACKWARD_DELETE_CHAR
        ^Widget released (.get (.getBuiltinWidgets reader) id)]
    ;; Replace the widget, not the key: history search looks for its name.
    (.put widgets id
          (reify Widget
            (apply [_]
              (let [buf (.getBuffer reader)
                    label (re-find #"\[Image \d+\]\z" (.upToCursor buf))]
                (if (contains? @client/attachments label)
                  (= (count label) (.backspace buf (int (count label))))
                  (.apply released))))))))

(defn- screen-keys! [^LineReaderImpl reader keys shortcut! point! finding?]
  (bind! keys ["\006"] #(shortcut! :search))
  (bind! keys ["\033c"] #(shortcut! :copy))
  (bind! keys ["\014"] #(shortcut! :repaint))
  (bind! keys ["\033[1;5B" "\033[1;5F"] #(shortcut! :live))
  (bind! keys ["\003"] #(if @finding? (shortcut! :interrupt) (.raise (.getTerminal reader) Terminal$Signal/INT)))
  (bind! keys (vec (MouseSupport/keys (.getTerminal reader)))
         #(let [event (.readMouseEvent reader)
                button (.getButton event)]
            (cond
              (= button MouseEvent$Button/WheelUp) (shortcut! :up)
              (= button MouseEvent$Button/WheelDown) (shortcut! :down)
              (= button MouseEvent$Button/Button1) (point! event)))))

(defn bind-keys!
  "Installs every key of a reader from `create`. Safe to repeat: a new
  definition of a function here takes effect after the next call."
  [^LineReaderImpl reader {:keys [suggest shortcut! selected screen point!]}]
  (let [^KeyMap keys (.get (.getKeyMaps reader) LineReader/MAIN)]
    (navigation! reader keys suggest selected shortcut! (:caret screen))
    (doseq [[key action] {"C" LineReader/FORWARD_CHAR "D" LineReader/BACKWARD_CHAR}]
      (.bind keys (Reference. action) ^Iterable [(str "\033[" key) (str "\033O" key)]))
    (bind! keys ["\033\r" "\033\n" "\033[13;2u" "\033[27;2;13~" "\n"]
           #(.write (.getBuffer reader) "\n"))
    ;; A pasted string is inserted as text by JLine, never interpreted as a chord.
    (bind! keys ["\017"] #(shortcut! :inspect))
    (bind! keys ["\024"] #(shortcut! :trace))
    (bind! keys ["\033[Z"] #(shortcut! :effort))
    (backspace! reader)
    (screen-keys! reader keys shortcut! point! (:draft screen))))

(defn create
  "Returns a line reader that draws through :draw!, with its :bindings."
  [^Terminal terminal suggest shortcut! {:keys [screen draw! point!]}]
  (let [selected (volatile! nil)
        finding? (:draft screen)
        visible (fn [line]
                  (when-not (or @finding? (= (:dismissed @selected) line))
                    (when (:dismissed @selected) (vreset! selected nil))
                    (suggest line)))
        bindings {:suggest visible :shortcut! shortcut! :selected selected :screen screen :point! point!}
        ;; JLine calls redisplay while holding its reader lock, also for
        ;; incremental history search. Don't paint the erased draft between reads.
        ^LineReaderImpl reader
        (proxy [LineReaderImpl] [terminal "Parensail"]
          (redisplay
            ([] (draw! (menu terminal (:theme @(:history screen)) visible selected this)) true)
            ([flush?] (when flush? (draw! (menu terminal (:theme @(:history screen)) visible selected this))))))]
    (doto reader
      (.setOpt LineReader$Option/DISABLE_EVENT_EXPANSION)
      (.setOpt LineReader$Option/ERASE_LINE_ON_FINISH)
      (.unsetOpt LineReader$Option/HISTORY_REDUCE_BLANKS)
      (.unsetOpt LineReader$Option/HISTORY_IGNORE_SPACE)
      (.setOpt LineReader$Option/BRACKETED_PASTE)
      (.setVariable LineReader/SECONDARY_PROMPT_PATTERN "  ")
      (.setVariable LineReader/BELL_STYLE "none")
      ;; Leave JLine's MOUSE option off. The core alone controls mouse reports.
      (.setVariable LineReader/AMBIGUOUS_BINDING (int 100)))
    (bind-keys! reader bindings)
    {:reader reader :bindings bindings}))
