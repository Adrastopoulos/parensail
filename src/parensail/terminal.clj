(ns parensail.terminal
  (:require [clojure.string :as str])
  (:import [java.io Closeable]
           [org.jline.keymap KeyMap]
           [org.jline.reader EndOfFileException LineReader LineReader$Option LineReaderBuilder
            Reference UserInterruptException Widget]
           [org.jline.terminal Terminal TerminalBuilder TerminalBuilder$SystemOutput]
           [org.jline.utils InfoCmp]))

(defn display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defn- editor [terminal approval?]
  (let [reader (-> (LineReaderBuilder/builder)
                   (.terminal terminal)
                   (.appName "Parensail")
                   ;; Code, file paths and exclamation marks aren't shell syntax.
                   (.option LineReader$Option/DISABLE_EVENT_EXPANSION true)
                   (.option LineReader$Option/HISTORY_REDUCE_BLANKS false)
                   (.option LineReader$Option/HISTORY_IGNORE_SPACE false)
                   (.option LineReader$Option/BRACKETED_PASTE true)
                   (.variable LineReader/DISABLE_HISTORY approval?)
                   (.variable LineReader/DISABLE_COMPLETION true)
                   (.variable LineReader/SECONDARY_PROMPT_PATTERN "    │ ")
                   (.variable LineReader/BELL_STYLE "none")
                   .build)
        ^KeyMap keys (.get (.getKeyMaps reader) LineReader/MAIN)]
    ;; Some emulators send CSI instead of SS3 even in application mode.
    (doseq [[key name] {"A" LineReader/UP_LINE_OR_HISTORY "B" LineReader/DOWN_LINE_OR_HISTORY
                        "C" LineReader/FORWARD_CHAR "D" LineReader/BACKWARD_CHAR}]
      (.bind keys (Reference. name) ^Iterable [(str "\033[" key) (str "\033O" key)]))
    (when-not approval?
      (.bind keys (reify Widget (apply [_] (.write (.getBuffer reader) "\n") true))
             ^Iterable ["\033\r" "\033\n" "\033[13;2u" "\n"]))
    reader))

(defrecord Console [^Terminal terminal input confirmation phase watcher discarded? color?]
  Closeable
  (close [_] (.close terminal)))

(defn open []
  ;; A remote or minimal host may lack terminfo for a newer xterm variant.
  ;; JLine still consults the system entry before using this built-in default.
  (when-let [type (System/getenv "TERM")]
    (when (str/starts-with? type "xterm-")
      (InfoCmp/setDefaultInfoCmp type ^String (InfoCmp/getDefaultInfoCmp "xterm-256color"))))
  (let [terminal (-> (TerminalBuilder/builder) (.system true)
                     (.systemOutput TerminalBuilder$SystemOutput/SysErrOrSysOut)
                     (.dumb false) .build)]
    (try
      ;; Keep echo and OS signal generation off between prompts, too. Ctrl+C is
      ;; for the current turn, not the JVM and all processes in its group.
      (.enterRawMode terminal)
      (->Console terminal (editor terminal false) (editor terminal true)
                 (volatile! :idle) (volatile! nil) (volatile! false)
                 (nil? (System/getenv "NO_COLOR")))
      (catch Exception e (.close terminal) (throw e)))))

(defn- style [ui code text]
  (if (:color? ui) (str "\033[" code "m" text "\033[0m") text))

(defn- write! [text]
  (binding [*out* *err*] (print text) (flush)))

(defn finish! [ui]
  (when ui
    (case @(:phase ui)
      :busy (write! "\r\033[2K")
      :speaking (write! "\n")
      nil)
    (vreset! (:phase ui) :idle)))

(defn message! [ui text]
  (finish! ui)
  (write! (str (display text) "\n")))

(defn status! [ui text]
  (when ui
    (finish! ui)
    (let [width (.getWidth ^Terminal (:terminal ui))
          line (str "  " text "…  Ctrl+C to stop")]
      (when (> width 4)
        (write! (style ui "2" (subs line 0 (min (count line) (dec width)))))
        (vreset! (:phase ui) :busy)))))

(defn emit! [ui chat? text]
  (when (and ui (not= :speaking @(:phase ui)))
    (finish! ui)
    (when chat?
      (write! (str "\n" (style ui "1;36" "Parensail") "\n"))
      (vreset! (:phase ui) :speaking)))
  (print (display text))
  (flush))

(defn intro! [ui workspace model direct? yes]
  (when ui
    (write! (str (style ui "1;36" "Parensail") "  " (if direct? "Clojure REPL" (display model))
                 "  ·  " (display workspace) "\n"
                 (style ui "2" "Enter submit  ·  Alt+Enter newline  ·  ↑ history  ·  Ctrl+C stop  ·  /help")
                 (when (and yes (not direct?)) "\nSandboxed cells run automatically. Host actions still ask.") "\n"))))

(defn- watch! [{:keys [^Terminal terminal watcher discarded?]}]
  ;; Outside a prompt, typeahead must never answer a future permission question
  ;; or start a new turn. Only Ctrl+C has a meaning while the agent is busy.
  (let [owner (Thread/currentThread)
        running (volatile! true)
        reader (.reader terminal)
        thread (Thread/startVirtualThread
                (fn []
                  (loop []
                    (let [c (.read reader (if @running 35 1))]
                      (cond
                        (or (= c 3) (= c -1)) (.interrupt owner)
                        (pos? c) (do (vreset! discarded? true) (recur))
                        @running (recur))))))]
    (vreset! watcher (fn [] (vreset! running false) (.join thread)))))

(defn- pause! [{:keys [watcher]}]
  (when-let [stop @watcher]
    (vreset! watcher nil)
    (stop)))

(defn working [ui f]
  (if-not ui
    (f)
    (do
      (watch! ui)
      (try (f)
           (finally
             (try (pause! ui) (finally (finish! ui))))))))

(defn- read! [^LineReader reader prompt]
  (try (.readLine reader ^String prompt)
       (catch UserInterruptException _ ::cancel)
       (catch EndOfFileException _ nil)))

(defn prompt! [ui direct?]
  (if-not ui
    (read-line)
    (do
      (when @(:discarded? ui)
        (message! ui "Input typed while busy was not submitted.")
        (vreset! (:discarded? ui) false))
      (write! "\n")
      (let [line (read! (:input ui) (style ui "1;32" (if direct? "clj › " "You › ")))]
        (if (= ::cancel line) "" line)))))

(defn confirm! [ui label]
  (if-not ui
    false
    (let [active? (some? @(:watcher ui))]
      (pause! ui)
      (finish! ui)
      (try
        (let [answer (read! (:confirmation ui) (style ui "1;33" (str label " [y/N] ")))]
          (and (string? answer) (contains? #{"y" "yes"} (str/lower-case answer))))
        (finally (when active? (watch! ui)))))))
