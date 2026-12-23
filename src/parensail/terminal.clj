(ns parensail.terminal
  "JLine owns the keyboard for the lifetime of a session. Background work can
  display events or request a decision, but never opens a second input reader."
  (:require [clojure.string :as str])
  (:import [java.io Closeable]
           [org.jline.keymap KeyMap]
           [org.jline.reader Candidate Completer EndOfFileException LineReader LineReader$Option
            LineReader$SuggestionType LineReaderBuilder Reference UserInterruptException Widget]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Terminal TerminalBuilder TerminalBuilder$SystemOutput]
           [org.jline.utils AttributedString InfoCmp]))

(defn display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defn- completer [suggest]
  (reify Completer
    (complete [_ _ line candidates]
      (doseq [[value description] (suggest (.line line))
              :when (and (not (str/blank? value)) (not (re-find #"[\s\p{C}]" value)))]
        (.add candidates (Candidate. value value nil description nil nil true))))))

(defn editor [terminal suggest decide!]
  (let [reader (-> (LineReaderBuilder/builder)
                   (.terminal terminal)
                   (.appName "Parensail")
                   (.completer (completer suggest))
                   (.option LineReader$Option/DISABLE_EVENT_EXPANSION true)
                   (.option LineReader$Option/HISTORY_REDUCE_BLANKS false)
                   (.option LineReader$Option/HISTORY_IGNORE_SPACE false)
                   (.option LineReader$Option/BRACKETED_PASTE true)
                   (.option LineReader$Option/COMPLETE_MATCHER_TYPO false)
                   (.variable LineReader/SUGGESTIONS_MIN_BUFFER_SIZE 1)
                   (.variable LineReader/TOO_MANY_CANDIDATES "partial")
                   (.variable LineReader/LIST_MAX 18)
                   (.variable LineReader/SECONDARY_PROMPT_PATTERN "  │ ")
                   (.variable LineReader/BELL_STYLE "none")
                   .build)
        ^KeyMap keys (.get (.getKeyMaps reader) LineReader/MAIN)]
    (.setAutosuggestion reader LineReader$SuggestionType/COMPLETER)
    (doseq [[key name] {"A" LineReader/UP_LINE_OR_HISTORY "B" LineReader/DOWN_LINE_OR_HISTORY
                        "C" LineReader/FORWARD_CHAR "D" LineReader/BACKWARD_CHAR}]
      (.bind keys (Reference. name) ^Iterable [(str "\033[" key) (str "\033O" key)]))
    (.bind keys (reify Widget (apply [_] (.write (.getBuffer reader) "\n") true))
           ^Iterable ["\033\r" "\033\n" "\033[13;2u" "\n"])
    ;; Bracketed paste inserts literal text; pasted y/yes cannot activate these widgets.
    (doseq [[key choice] {"y" true "n" false "a" :session}]
      (.bind keys (reify Widget (apply [_] (decide! choice) true)) ^Iterable [(str "\033" key)]))
    reader))

(defrecord Console [^Terminal terminal ^LineReaderImpl input prompt activity color?]
  Closeable
  (close [_] (.close terminal)))

(defn open [suggest decide!]
  (when-let [type (System/getenv "TERM")]
    (when (str/starts-with? type "xterm-")
      (InfoCmp/setDefaultInfoCmp type ^String (InfoCmp/getDefaultInfoCmp "xterm-256color"))))
  (let [terminal (-> (TerminalBuilder/builder) (.system true)
                     (.systemOutput TerminalBuilder$SystemOutput/SysErrOrSysOut)
                     (.dumb false) .build)]
    (try
      (.enterRawMode terminal)
      (->Console terminal (editor terminal suggest decide!) (atom "› ") (atom nil)
                 (nil? (System/getenv "NO_COLOR")))
      (catch Exception e (.close terminal) (throw e)))))

(defn- style [ui code text]
  (if (:color? ui) (str "\033[" code "m" text "\033[0m") text))

(defn- width [ui]
  (max 1 (dec (.getWidth ^Terminal (:terminal ui)))))

(defn- fit [n text]
  (let [s (AttributedString. ^String text)
        length (.columnLength s)]
    (if (<= length n) text (str "…" (.columnSubSequence s (inc (- length n)) length)))))

(defn message! [ui text]
  (if ui
    (.printAbove ^LineReader (:input ui) ^String (display (str text)))
    (binding [*out* *err*] (println (display (str text))))))

(defn intro! [ui workspace model direct? mode]
  (let [home (str (System/getProperty "user.home") "/")
        dir (if (str/starts-with? workspace home) (str "~/" (subs workspace (count home))) workspace)
        info (str (if direct? "REPL" (display model))
                  (case mode :read-only "  read-only" :ask "  ask" :auto "  auto" ""))
        space (- (width ui) (count info) 14)]
    (reset! (:prompt ui) (style ui "1;32" (if direct? "clj › " "› ")))
    (.printAbove ^LineReader (:input ui)
                 ^String (str (style ui "1;36" "Parensail") "  " info
                              (when (> space 3) (style ui "2" (str "  " (fit space (display dir)))))))))

(defn- activity-label [ui]
  (when-let [{:keys [started phase cells]} @(:activity ui)]
    (let [sec (quot (- (System/nanoTime) started) 1000000000)
          counts (when (pos? cells) (str "  " cells (if (= cells 1) " cell" " cells")))
          text (str phase counts "  " sec "s")]
      (when (> (width ui) 14)
        (style ui "2" (fit (- (width ui) 6) text))))))

(defn refresh! [{:keys [^LineReaderImpl input] :as ui}]
  (when (.isReading input)
    (.setRightPrompt input (or (activity-label ui) ""))
    (.redisplay input)))

(defn status! [ui phase]
  (when ui
    (swap! (:activity ui) #(when % (assoc % :phase phase)))
    (refresh! ui)))

(defn begin! [ui]
  (when ui
    (reset! (:activity ui) {:started (System/nanoTime) :phase "Working" :cells 0})
    (refresh! ui)))

(defn finish! [ui]
  (when ui (reset! (:activity ui) nil) (refresh! ui)))

(defn prompt! [{:keys [^LineReader input prompt] :as ui}]
  (if-not ui
    (read-line)
    (let [^Character mask nil]
      (try (.readLine input ^String @prompt ^String (activity-label ui) mask nil)
           (catch UserInterruptException _ ::interrupt)
           (catch EndOfFileException _ nil)))))

(defn- preview [text]
  (str/replace (display text) "%" "%%"))

(defn stream
  "Print whole lines into scrollback, with the current partial line above the draft."
  [{:keys [^LineReaderImpl input prompt] :as ui}]
  (let [partial (StringBuilder.)
        prefix @prompt]
    (fn [chunk]
      (let [text (str partial chunk)
            cut (if chunk (inc (.lastIndexOf text "\n")) (count text))]
        (.setLength partial 0)
        (.append partial (subs text cut))
        (let [p (if (pos? (.length partial)) (str (preview (str partial)) "\n" prefix) prefix)]
          (reset! prompt p)
          (.setPrompt input p))
        (if (pos? cut) (message! ui (subs text 0 cut)) (refresh! ui))))))
