(ns parensail.terminal
  "What the interface shows and how it reads a line. It runs in the live image:
  keys arrive from the core, and frames go back to it."
  (:require [clojure.string :as str]
            [parensail.attachment :as attachment]
            [parensail.client :as client]
            [parensail.editor :as editor]
            [parensail.markdown :as markdown]
            [parensail.pager :as pager]
            [parensail.screen :as screen])
  (:import [java.io Closeable OutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.reader EndOfFileException LineReader UserInterruptException Widget]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Attributes$LocalFlag Size Terminal Terminal$Signal Terminal$SignalHandler]
           [org.jline.terminal.impl LineDisciplineTerminal]
           [org.jline.utils AttributedString]))

(defn display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defrecord Console [^Terminal terminal ^LineReaderImpl input bindings prompt activity inspector view color? screen]
  Closeable
  (close [_] (.close terminal)))

(declare refresh! parts)

(defn virtual
  "A terminal without a device. Its input comes from input!, and JLine's own
  output goes nowhere, because every frame goes through the screen."
  ^LineDisciplineTerminal [cols rows]
  (let [terminal (LineDisciplineTerminal. "parensail" "xterm-256color" (OutputStream/nullOutputStream)
                                          StandardCharsets/UTF_8)
        ;; As a signal, Ctrl+C would overtake the keys that were typed before it.
        attributes (doto (.getAttributes terminal) (.setLocalFlag Attributes$LocalFlag/ISIG false))]
    (doto terminal
      (.setAttributes attributes)
      (.setSize (Size. cols rows)))))

(defn input! [{:keys [^LineDisciplineTerminal terminal]} ^String text]
  (.processInputBytes terminal (.getBytes text StandardCharsets/UTF_8)))

(defn resize! [{:keys [^Terminal terminal]} cols rows]
  (.setSize terminal (Size. cols rows))
  (.raise terminal Terminal$Signal/WINCH))

(defn- widgets! [{:keys [^Terminal terminal ^LineReaderImpl input screen] :as ui}]
  (let [widgets (.getWidgets input)
        ^Widget init (.get widgets LineReader/CALLBACK_INIT)]
    (.put widgets "parensail-refresh" (reify Widget (apply [_] (.redisplay input))))
    (.put widgets LineReader/CALLBACK_INIT
          (reify Widget
            (apply [_]
              (.apply init)
              (screen/begin-read! screen)
              (let [previous (volatile! nil)
                    handler (reify Terminal$SignalHandler
                              (handle [_ signal]
                                (when-let [^Terminal$SignalHandler resize @previous] (.handle resize signal))
                                (refresh! ui)))]
                (vreset! previous (.handle terminal Terminal$Signal/WINCH handler)))
              true))))
  ui)

(defn- colors? []
  (nil? (System/getenv "NO_COLOR")))

(defn open
  "The interface on a terminal. suggest completes a line, shortcut! takes an
  action, and view returns the status to show. options are those of screen/open."
  [^Terminal terminal suggest shortcut! view options]
  (let [color? (colors?)
        screen (screen/open terminal color? options)
        current (volatile! nil)
        ;; JLine hides an error of a widget. Report one, or a broken change to
        ;; the drawing code would only leave a frozen screen.
        draw! (fn [menu]
                (try (screen/draw! @current menu (parts @current))
                     (catch InterruptedException e (throw e))
                     (catch Exception e ((:defect! screen) e))))
        ;; Esc clears a selection before it closes a panel or stops work.
        route! (fn [action]
                 (if (and (= action :escape) @(:selection screen))
                   (screen/shortcut! @current action)
                   (shortcut! action)))
        {:keys [reader bindings]} (editor/create terminal suggest route!
                                                 {:screen screen :draw! draw! :point! #(screen/point! @current %)})
        ui (->Console terminal reader bindings (atom nil) (atom nil) (atom nil) view color? screen)]
    (.enterRawMode terminal)
    (vreset! current ui)
    (widgets! ui)))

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

(defn compact-label [text n]
  (clip (one-line text) n))

(defn- print! [ui ^String text]
  (screen/append! (:screen ui) :styled text)
  (refresh! ui))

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
    (print! ui (str (style ui "36" "  · ") (clip (one-line title) (- (width ui) 5))))
    (trace! ui "  clj  " code)))

(defn completed! [ui title code result]
  ;; A small read is one row, not its entire answer. The viewer keeps both
  ;; the exact cell and the unabridged output returned to the model.
  (let [width (width ui)
        title (compact-label title (max 1 (- width 5)))
        room (- width 7 (.columnLength (AttributedString. ^String title)))
        detail (cond
                 (and (< (count result) 60) (not (str/blank? result)) (not= "nil" result)) (str "→ " result)
                 (and (<= (count code) 100) (not (str/includes? code "\n"))) code)]
    (print! ui (str (style ui "32" "  ✓ ") title
                    (when (and detail (>= room 12)) (style ui "2" (str "   " (compact-label detail room))))))))

(defn sources! [ui sources detailed?]
  (if (empty? sources)
    (note! ui "No search results.")
    (doseq [[i {:keys [title url snippet]}] (map-indexed vector sources)]
      (let [label (str "  " (inc i) "  ")]
        (print! ui (str (style ui "1;36" label) (clip (one-line title) (max 1 (- (width ui) 6)))
                        "\n     " (style ui "36" (display url))
                        (when (and detailed? (not (str/blank? snippet)))
                          (str "\n     " (style ui "2" (clip (one-line snippet) (max 1 (- (width ui) 6))))))))))))

(defn command-result! [ui exit out]
  (let [lines (remove str/blank? (str/split-lines out))]
    (if (zero? exit)
      (trace! ui "    ✓  " (if (seq lines) (str/join " · " (take-last 2 lines)) "exit 0") "32")
      ;; The tail usually has the cause; a traceback header alone rarely helps.
      (let [cause (take-last 3 lines)]
        (trace! ui (str "    !  exit " exit "  ") (last cause) "31")
        (doseq [line (butlast cause)] (trace! ui "       " line))))))

(defn change! [ui {:keys [path line added removed hunks] :as event}]
  (let [cols (width ui)
        excerpt (fn [xs n sign color]
                  (map-indexed (fn [i text]
                                 (style ui color
                                        (clip (format "  %4d %s %s" (+ n i) sign
                                                      (str/replace (display text) "\t" "  ")) cols)))
                               (take 3 xs)))
        rows (mapcat (fn [{:keys [line old-line before after]}]
                       (concat (excerpt before (or old-line line) "−" "31")
                               (excerpt after line "+" "32")))
                     (or hunks [event]))
        hidden (- (+ added removed) (count rows))
        counts (str "  +" added " −" removed)]
    (print! ui (str/join "\n"
                         (concat [(str (style ui "1" (clip (str "  " (one-line path) ":" line)
                                                           (max 1 (- cols (count counts)))))
                                       (style ui "2" counts))]
                                 rows
                                 (when (pos? hidden) [(style ui "2" (str "       … " hidden " more lines"))]))))))

(defn duration [nanos]
  (let [s (quot nanos 1000000000)]
    (cond
      (>= s 3600) (format "%dh %02dm" (quot s 3600) (mod (quot s 60) 60))
      (>= s 60) (format "%dm %02ds" (quot s 60) (mod s 60))
      :else (str s "s"))))

(defn elapsed [started]
  (let [nanos (- (System/nanoTime) started)]
    (if (< nanos 1000000000) (str (quot nanos 1000000) "ms") (duration nanos))))

(defn- activity-label [{:keys [started phase cells queue progress paused files]} width]
  (when started
    (let [queued (count queue)
          time (- (or paused (System/nanoTime)) started)
          mark (if paused "!" (nth "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" (mod (quot time 160000000) 10)))
          detail (str (when (pos? queued) (str " · " queued " pending"))
                      (when (and (pos? cells) (>= width 46)) (str " · " cells (if (= cells 1) " cell" " cells")))
                      (when (and (seq files) (>= width 72)) (str " · " (count files) (if (= 1 (count files)) " file" " files")))
                      (when (>= time 1000000000) (str " · " (duration time))))
          room (- width 5 (count detail))]
      (str mark " " (clip (if progress (str phase " · " progress) phase) (max 5 room)) detail))))

(defn- display-panel [ui opened cols height]
  (let [{:keys [heading lines]} (pager/visible (pager/layout opened cols height))]
    (str (style ui "36" (clip (str "  " (one-line heading)) cols)) "\n"
         (str/join "\n" (map #(str (style ui "2" "  ┃ ") %) lines)) "\n")))

(defn- queued-line [ui queue width]
  (when-let [item (some #(when (#{:steer :follow-up} (:kind %)) %) queue)]
    (let [prefix (if (= :steer (:kind item)) "  Steer  " "  Next  ")
          hint (when (and (> width 48) (= 1 (count queue))) "  Alt+↑ edit")]
      (str (style ui "33" prefix) (clip (one-line (:label item)) (max 1 (- width (count prefix) (count hint))))
           (style ui "2" (or hint "")) "\n"))))

(defn parts [{:keys [view color? prompt activity ^Terminal terminal] :as ui}]
  (let [cols (width ui)
        height (.getHeight terminal)
        state @activity
        info (when view (view))
        opened (some-> (:inspector ui) deref)]
    {:info (when info (assoc info :color? color? :paused? (:paused state)
                             :input (or (:input info) (when state (:previous-input info)))
                             :activity (activity-label state cols)))
     :overlay (when opened (display-panel ui opened cols height))
     :preview @prompt :queue (queued-line ui (:queue state) cols)}))

(defn rebind!
  "Applies new definitions of the key handlers to the open editor."
  [{:keys [input bindings]}]
  (editor/bind-keys! input bindings))

(defn refresh! [{:keys [^LineReaderImpl input]}]
  ;; Widget calls acquire JLine's lock before touching either the buffer or
  ;; Display. A read can end between isReading and callWidget; the next read
  ;; always paints the current state in CALLBACK_INIT.
  (when (.isReading input)
    (try (.callWidget input "parensail-refresh")
         (catch IllegalStateException e (when (.isReading input) (throw e))))))

(defn- layout [ui opened]
  (pager/layout opened (width ui) (.getHeight ^Terminal (:terminal ui))))

(defn browse! [ui heading body]
  (reset! (:inspector ui) (layout ui (pager/document heading body)))
  (refresh! ui))

(defn inspect! [{:keys [inspector] :as ui} cells action]
  (let [current @inspector]
    (when (or (= action :inspect) (and current (#{:back :forward :older :newer :accept :escape} action)))
      (cond
        (nil? current) (if-let [panel (pager/open-cells cells)]
                         (reset! inspector (layout ui panel))
                         (note! ui "No completed cells."))
        (#{:escape :inspect :accept} action) (reset! inspector nil)
        :else (reset! inspector (layout ui (pager/move (layout ui current) action))))
      (refresh! ui)
      true)))

(defn tick! [{:keys [activity screen] :as ui}]
  (let [notice (:notice screen)
        expired? (when-let [until (and notice (:until @notice))] (> (System/nanoTime) until))]
    (when expired? (vreset! notice nil))
    (when (or expired? (and @activity (not (:paused @activity)))) (refresh! ui))))

(defn status! [ui phase]
  (swap! (:activity ui) #(when % (assoc % :phase (one-line phase) :progress nil)))
  (refresh! ui))

(defn pause!
  "Stops the clock of the current work while the core waits for a decision."
  [ui on?]
  (let [now (System/nanoTime)]
    (swap! (:activity ui)
           (fn [{:keys [paused phase before] :as state}]
             (cond
               (nil? state) nil
               (and on? (not paused)) (assoc state :paused now :before phase :phase "Waiting for you" :progress nil)
               (and (not on?) paused) (-> (dissoc state :paused :before) (assoc :phase before)
                                          (update :started + (- now paused)))
               :else state)))
    (refresh! ui)))

(defn progress! [ui text]
  ;; The UI ticker samples the latest output, never one repaint per write.
  (when-let [line (last (remove str/blank? (str/split text #"[\r\n]")))]
    (swap! (:activity ui) #(when % (assoc % :progress (one-line line))))))

(defn begin! [ui queue]
  (reset! (:activity ui) {:started (System/nanoTime) :phase "Working" :cells 0 :queue queue})
  (refresh! ui))

(defn finish! [ui]
  (reset! (:activity ui) nil)
  (refresh! ui))

(defn images!
  "Shows one line for each image of a message."
  [ui message]
  (doseq [line (attachment/captions message)] (note! ui (str "    " line))))

(defn echo! [ui line]
  (screen/append! (:screen ui) :user line)
  (refresh! ui)
  (images! ui (attachment/content (attachment/prompt line @client/attachments))))

(defn- assistant-block [ui source first?]
  (let [rows (str/split-lines (markdown/render source (min 108 (max 1 (- (width ui) 2))) (:color? ui)))]
    (when (seq rows)
      (str (if first? (style ui "1;36" "• ") "  ") (str/join "\n  " rows)))))

(defn prompt! [{:keys [^LineReader input] :as ui}]
  (let [^Character mask nil]
    (try
      (.readLine input "" nil mask nil)
      (catch UserInterruptException e
        ;; Ctrl+C clears the composer, not the user's work. Like other input,
        ;; an unsent draft stays in JLine memory only, never in the journal.
        (let [draft (.getPartialLine e)]
          (when-let [inspector (:inspector ui)] (reset! inspector nil))
          (when-not (str/blank? draft) (.add (.getHistory input) ^String draft)))
        ::interrupt)
      (catch EndOfFileException _ nil))))

(defn answer! [ui source]
  (when-not (str/blank? source)
    (screen/append! (:screen ui) :markdown source)
    (refresh! ui)))

(defn diff! [ui source]
  (let [fence (apply str (repeat (inc (reduce max 2 (map count (re-seq #"~{3,}" source)))) "~"))]
    (answer! ui (str fence "diff\n" source "\n" fence))))

(defn stdout-stream
  "One-shot prompts have no editable prompt for a preview. Emit completed
  blocks to stdout, keeping a partial list, table or code fence together."
  [^Terminal terminal]
  (let [tail (StringBuilder.)
        color? (colors?)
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
  "Stream only the growing Markdown block as a preview. Once a block is
  stable it becomes scrollable and subsequent frames never parse it again."
  [{:keys [prompt ^Terminal terminal screen] :as ui}]
  (let [tail (StringBuilder.)
        body (StringBuilder.)
        printed? (volatile! false)
        drawn (volatile! 0)
        newline? (volatile! false)]
    (fn [^String chunk]
      (when chunk
        (.append tail chunk)
        (.append body chunk)
        (when (.contains chunk "\n") (vreset! newline? true)))
      (let [now (System/nanoTime)]
        (when (or (nil? chunk) (> (- now @drawn) 45000000))
          (vreset! drawn now)
          (let [source (str tail)
                cut (cond (nil? chunk) (count source) @newline? (markdown/boundary source) :else 0)
                block (when (pos? cut) (not-empty (subs source 0 cut)))
                _ (vreset! newline? false)
                _ (.delete tail 0 cut)
                rows (max 1 (if (:inline? screen) (min 8 (quot (.getHeight terminal) 2)) (.getHeight terminal)))
                preview (when (pos? (.length tail))
                          (some->> (assistant-block ui (str tail) (not (or @printed? block)))
                                   str/split-lines (take-last rows) (str/join "\n")))]
            (reset! prompt (when (seq preview) (str (when (or @printed? block) "\n") preview "\n")))
            (when block (screen/append! screen (if @printed? :continuation :reply) block))
            (when (nil? chunk) (reset! (:reply screen) (str body)))
            (refresh! ui)
            (when block (vreset! printed? true))))))))
