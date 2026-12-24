(ns parensail.terminal
  "The editor owns stdin. Only trusted, locally produced styling reaches JLine."
  (:require [clojure.string :as str]
            [parensail.editor :as editor]
            [parensail.markdown :as markdown])
  (:import [java.io Closeable]
           [org.jline.reader EndOfFileException LineReader UserInterruptException]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Terminal TerminalBuilder TerminalBuilder$SystemOutput]
           [org.jline.utils AttributedString InfoCmp]))

(defn display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defrecord Console [^Terminal terminal ^LineReaderImpl input prompt activity color?]
  Closeable
  (close [_] (.close terminal)))

(defn open [suggest decide! shortcut!]
  ;; A remote host may lack the terminfo of a newer xterm variant.
  (when-let [type (System/getenv "TERM")]
    (when (str/starts-with? type "xterm-")
      (InfoCmp/setDefaultInfoCmp type ^String (InfoCmp/getDefaultInfoCmp "xterm-256color"))))
  (let [terminal (-> (TerminalBuilder/builder) (.system true)
                     (.systemOutput TerminalBuilder$SystemOutput/SysErrOrSysOut)
                     (.dumb false) .build)]
    (try
      (.enterRawMode terminal)
      (->Console terminal (editor/create terminal suggest decide! shortcut!) (atom "› ")
                 (atom nil) (nil? (System/getenv "NO_COLOR")))
      (catch Exception e (.close terminal) (throw e)))))

(defn- style [ui code text]
  (if (:color? ui) (str "\033[" code "m" text "\033[0m") text))

(defn- width [ui]
  (let [n (.getWidth ^Terminal (:terminal ui))]
    (if (pos? n) (max 1 (dec n)) 79)))

(defn- clip [text n]
  (let [s (AttributedString. ^String text)]
    (if (<= (.columnLength s) n) text
        (str (.columnSubSequence s 0 (max 0 (dec n))) "…"))))

(defn- one-line [text]
  (-> (str text) (str/replace #"\s+" " ") str/trim display))

(defn- print! [ui ^String text]
  (.printAbove ^LineReader (:input ui) text))

(defn message! [ui text]
  (if ui
    (print! ui (display (str text)))
    (binding [*out* *err*] (println (display (str text))))))

(defn prose! [ui text]
  (print! ui (str/join "\n" (markdown/text-lines (str text) (width ui)))))

(defn note! [ui text]
  (print! ui (style ui "2" (display (str text)))))

(defn error! [ui text]
  (print! ui (str (style ui "1;31" "! ") (display (str text)))))

(defn trace!
  ([ui label text] (trace! ui label text "2"))
  ([ui label text color]
   (let [n (min 112 (width ui))]
     (print! ui (style ui color (clip (str label (one-line text)) n))))))

(defn cell! [ui title code]
  (if title
    (let [cols (min 120 (width ui))
          title (clip (one-line title) (max 1 (- cols 2)))
          room (- cols 5 (.columnLength (AttributedString. ^String title)))]
      (print! ui (str "  " title (when (>= room 18) (style ui "2" (str "   " (clip (one-line code) room)))))))
    (trace! ui "  clj  " code)))

(defn change! [ui {:keys [path line before after added removed]}]
  (let [excerpt (fn [xs sign color]
                  (map-indexed (fn [i text]
                                 (style ui color
                                        (clip (format "  %4d %s %s" (+ line i) sign
                                                      (str/replace (display text) "\t" "  "))
                                              (width ui))))
                               (take 3 xs)))
        rows (concat (excerpt before "−" "31") (excerpt after "+" "32"))
        hidden (- (+ added removed) (count rows))]
    (print! ui (str/join "\n"
                         (concat [(style ui "1" (clip (str "  " (one-line path) ":" line) (width ui)))]
                                 rows
                                 (when (pos? hidden) [(style ui "2" (str "       … " hidden " more lines"))]))))))

(defn intro! [ui workspace model direct? mode]
  (let [home (str (System/getProperty "user.home") "/")
        path (if (str/starts-with? workspace home) (str "~/" (subs workspace (count home))) workspace)
        info (str (if direct? "REPL" (one-line model))
                  (case mode :read-only "  read-only" :ask "  ask" :auto "  auto" ""))
        cols (width ui)
        label (clip info (max 1 (- cols 12)))
        space (- cols (count label) 15)
        dir (one-line path)
        short-dir (if (> (count dir) (min space 44))
                    (let [parts (str/split dir #"/")
                          tail (str "…/" (str/join "/" (take-last 2 parts)))]
                      (if (<= (count tail) space) tail (str "…/" (last parts))))
                    dir)]
    (reset! (:prompt ui) (style ui "1;32" (if direct? "clj › " "› ")))
    (print! ui (str (style ui "1;36" "Parensail") "  " label
                    (when (> space 3) (style ui "2" (str "   " (clip short-dir space))))))))

(defn duration [nanos]
  (let [s (quot nanos 1000000000)]
    (cond
      (>= s 3600) (format "%dh %02dm" (quot s 3600) (mod (quot s 60) 60))
      (>= s 60) (format "%dm %02ds" (quot s 60) (mod s 60))
      :else (str s "s"))))

(defn elapsed [started]
  (duration (- (System/nanoTime) started)))

(defn- activity-label [ui]
  (when-let [{:keys [started phase cells queue progress paused]} @(:activity ui)]
    (let [n (min 82 (- (width ui) 5))
          queued (count queue)
          pending (if (pos? queued) (str " · " queued " pending") "")
          count-label (if (pos? cells) (str " · " cells (if (= cells 1) " cell" " cells")) "")
          time (duration (- (or paused (System/nanoTime)) started))
          suffix (str pending count-label " · " time)]
      (when (and (> n 8) (not= phase "Writing"))
        (style ui (if paused "1;33" "2")
               (if (> n (+ (count suffix) 4))
                 (str (clip (if progress (str phase " · " progress) phase) (- n (count suffix))) suffix)
                 (clip (str phase " · " time) n)))))))

(defn refresh! [{:keys [^LineReaderImpl input] :as ui}]
  (when (.isReading input)
    (.setRightPrompt input (str/replace (or (activity-label ui) "") "%" "%%"))
    (.redisplay input)))

(defn status! [ui phase]
  (swap! (:activity ui) #(when % (assoc % :phase (one-line phase) :progress nil)))
  (refresh! ui))

(defn await-approval! [ui label decision]
  ;; Freeze elapsed work while consent is pending, including inside a cell.
  (let [paused (System/nanoTime)
        [before] (swap-vals! (:activity ui)
                             #(when % (assoc % :paused paused :phase label :progress nil)))]
    (try
      (refresh! ui)
      @decision
      (finally
        (swap! (:activity ui)
               #(when % (-> % (dissoc :paused) (assoc :phase (:phase before))
                            (update :started + (- (System/nanoTime) paused)))))
        (refresh! ui)))))

(defn progress! [ui text]
  ;; The UI ticker renders at most one sample per second, not one per write.
  (when-let [line (last (remove str/blank? (str/split text #"[\r\n]")))]
    (swap! (:activity ui) #(when % (assoc % :progress (one-line line))))))

(defn begin! [ui queue]
  (reset! (:activity ui) {:started (System/nanoTime) :phase "Working" :cells 0 :queue queue})
  (refresh! ui))

(defn finish! [ui]
  (reset! (:activity ui) nil)
  (refresh! ui))

(defn- echo! [ui line]
  ;; A pasted task is one turn. Don't leave hundreds of repeated rows in the
  ;; scrollback, or render the model's in-progress text as part of the draft.
  (let [cols (max 2 (- (width ui) 3))
        rows (markdown/text-lines line cols)
        preview (if (> (count rows) 6)
                  (concat (take 3 rows) [(str "… " (- (count rows) 4) " lines")] [(last rows)]) rows)]
    (print! ui (str (style ui "1;32" "› ") (str/join "\n  " preview)))))

(defn- assistant-block [ui source first?]
  (let [rows (str/split-lines (markdown/render source (min 108 (max 1 (- (width ui) 2))) (:color? ui)))]
    (when (seq rows)
      (str (if first? (style ui "1;36" "• ") "  ") (str/join "\n  " rows)))))

(defn prompt! [{:keys [^LineReader input prompt] :as ui}]
  (let [^Character mask nil]
    (try
      (let [right (str/replace (or (activity-label ui) "") "%" "%%")
            line (.readLine input ^String @prompt ^String right mask nil)]
        (when-not (str/blank? line) (echo! ui line))
        line)
      (catch UserInterruptException e
        ;; Ctrl+C clears the composer, not the user's work. Like other input,
        ;; an unsent draft stays in JLine memory only, never in the journal.
        (let [draft (.getPartialLine e)]
          (when-not (str/blank? draft) (.add (.getHistory input) ^String draft)))
        ::interrupt)
      (catch EndOfFileException _ nil))))

(defn- render [ui source]
  (markdown/render source (min 108 (width ui)) (:color? ui)))

(defn answer! [ui source]
  (when-not (str/blank? source)
    (print! ui (render ui source))))

(defn diff! [ui source]
  (let [fence (apply str (repeat (inc (reduce max 2 (map count (re-seq #"~{3,}" source)))) "~"))]
    (answer! ui (str fence "diff\n" source "\n" fence))))

(defn stdout-stream
  "One-shot prompts have no editable prompt for a preview. Emit completed
  blocks to stdout, keeping a partial list, table or code fence together."
  [^Terminal terminal]
  (let [tail (StringBuilder.)
        color? (nil? (System/getenv "NO_COLOR"))
        printed? (volatile! false)]
    (fn [^String chunk]
      (when chunk (.append tail chunk))
      (when (and (pos? (.length tail)) (or (nil? chunk) (.contains chunk "\n")))
        (let [cut (if chunk (markdown/boundary (str tail)) (.length tail))]
          (when (pos? cut)
            (let [block (markdown/render (.substring tail 0 cut) (width {:terminal terminal}) color?)]
              (.delete tail 0 cut)
              (when-not (str/blank? block)
                (when @printed? (println))
                (println block)
                (flush)
                (vreset! printed? true)))))))))

(defn stream
  "Only stable Markdown blocks enter scrollback. The growing block occupies a
  bounded preview, owned by JLine so that a concurrent draft stays editable."
  [{:keys [^LineReaderImpl input prompt terminal] :as ui}]
  (let [tail (StringBuilder.)
        prefix @prompt
        printed? (volatile! false)
        drawn (volatile! 0)]
    (fn [^String chunk]
      (when chunk (.append tail chunk))
      (let [now (System/nanoTime)]
        (when (or (nil? chunk) (> (- now @drawn) 65000000))
          (vreset! drawn now)
          (let [source (str tail)
                cut (if chunk (markdown/boundary source) (count source))
                block (when (pos? cut) (assistant-block ui (subs source 0 cut) (not @printed?)))
                _ (.delete tail 0 cut)
                rows (max 1 (min 8 (quot (.getHeight ^Terminal terminal) 2)))
                preview (when (pos? (.length tail))
                          (some->> (assistant-block ui (str tail) (not (or @printed? (seq block))))
                                   str/split-lines (take-last rows) (str/join "\n")))
                p (if (str/blank? preview) prefix
                      (str (when @printed? "\n") (str/replace preview "%" "%%") "\n" prefix))]
            (reset! prompt p)
            (.setPrompt input p)
            (if (str/blank? block)
              (refresh! ui)
              (do (print! ui (str (when @printed? "\n") block))
                  (vreset! printed? true)))))))))
