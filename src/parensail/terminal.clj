(ns parensail.terminal
  "The editor owns stdin. Only trusted, locally produced styling reaches JLine."
  (:require [clojure.string :as str]
            [parensail.approval :as approval]
            [parensail.editor :as editor]
            [parensail.markdown :as markdown]
            [parensail.pager :as pager]
            [parensail.ribbon :as ribbon]
            [parensail.screen :as screen])
  (:import [java.io Closeable]
           [org.jline.reader EndOfFileException LineReader UserInterruptException Widget]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal Terminal Terminal$Signal Terminal$SignalHandler TerminalBuilder TerminalBuilder$SystemOutput]
           [org.jline.utils AttributedString InfoCmp ShutdownHooks ShutdownHooks$Task]))

(defn display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defrecord Console [^Terminal terminal ^LineReaderImpl input prompt activity inspector view color? screen close!]
  Closeable
  (close [_] (close!)))

(declare refresh! composer parts)

(defn- widgets! [{:keys [^Terminal terminal ^LineReaderImpl input screen] :as ui}]
  (let [widgets (.getWidgets input)
        ^Widget init (.get widgets LineReader/CALLBACK_INIT)]
    (.put widgets "parensail-refresh"
          (reify Widget
            (apply [_]
              (when-not screen (.setPrompt input (composer ui)))
              (.redisplay input))))
    (.put widgets LineReader/CALLBACK_INIT
          (reify Widget
            (apply [_]
              (.apply init)
              ;; A consent request may arrive between reads. The first frame
              ;; must use current state, not the state at the last keypress.
              (if screen (screen/track! screen terminal) (.setPrompt input (composer ui)))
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

(defn- start [^Terminal terminal suggest decide! shortcut! view screen close!]
  (let [current (volatile! nil)
        draw! (fn [menu] (screen/draw! @current menu (parts @current)))
        ;; Esc clears a selection before it closes a panel or stops work.
        route! (fn [action]
                 (if (and (= action :escape) screen @(:selection screen))
                   (screen/shortcut! @current action)
                   (shortcut! action)))
        input (editor/create terminal suggest decide! route!
                             {:screen screen :draw! draw! :point! #(screen/point! @current %)})
        ui (->Console terminal input (atom nil) (atom nil) (atom nil) view (colors?) screen close!)]
    (.enterRawMode terminal)
    (when screen (screen/enter! terminal))
    (vreset! current ui)
    (widgets! ui)))

(defn open [^Terminal terminal suggest decide! shortcut! view]
  (start terminal suggest decide! shortcut! view nil #(.close terminal)))

(defn connect [suggest decide! shortcut! view inline? mouse?]
  ;; Register *before* TerminalBuilder registers its own closer. On shutdown
  ;; the alternate screen must be left while the terminal is still open.
  (when-let [type (System/getenv "TERM")]
    (when (str/starts-with? type "xterm-")
      (InfoCmp/setDefaultInfoCmp type ^String (InfoCmp/getDefaultInfoCmp "xterm-256color"))))
  (let [active (atom nil)
        hook (ShutdownHooks/add
              (reify ShutdownHooks$Task
                (run [_] (when-let [leave! (first (reset-vals! active nil))] (leave!)))))]
    (try
      (let [terminal (-> (TerminalBuilder/builder) (.system true)
                         (.systemOutput TerminalBuilder$SystemOutput/SysErrOrSysOut)
                         (.dumb false) .build)
            screen (when (and (not inline?) (screen/supported? terminal))
                     (assoc (screen/open terminal (colors?)) :mouse? mouse?))
            close! (fn []
                     (when @active
                       (try (.run hook)
                            (finally (ShutdownHooks/remove hook) (.close terminal)))))]
        (try
          (reset! active #(when screen (screen/leave! screen terminal)))
          (assoc (start terminal suggest decide! shortcut! view screen close!) :active active)
          (catch Throwable t (close!) (throw t))))
      (catch Throwable t (ShutdownHooks/remove hook) (throw t)))))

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
  (if-let [screen (:screen ui)]
    (do (screen/append! screen :styled text) (refresh! ui))
    (.printAbove ^LineReader (:input ui) text)))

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

(defn- approval-view [state cols height]
  (when-let [request (:approval state)]
    (approval/visible (approval/layout request cols height) (- cols 2))))

(defn- panel-height [height lines]
  (if lines (- height 1 (count lines)) height))

(defn- parts [{:keys [view color? prompt activity ^Terminal terminal] :as ui}]
  (let [cols (width ui)
        height (.getHeight terminal)
        state @activity
        info (when view (view))
        opened (some-> (:inspector ui) deref)
        {:keys [lines controls]} (approval-view state cols height)]
    {:width cols :height height
     :info (when info (assoc info :color? color? :paused? (:paused state)
                             :input (or (:input info) (when state (:previous-input info)))
                             :activity (activity-label state cols)))
     :overlay (when opened (display-panel ui opened cols (panel-height height lines)))
     :preview @prompt :queue (queued-line ui (:queue state) cols)
     :approval (when controls
                 (str (str/join "\n" (map #(str (style ui "33" "  ┃ ") %) lines)) "\n"
                      (style ui "1;33" (str "  " (clip controls (max 1 (- cols 2))))) "\n"))}))

(defn- composer [ui]
  (let [{:keys [width height info overlay preview queue approval]} (parts ui)
        {:keys [^AttributedString header ^AttributedString footer ^AttributedString working]} (ribbon/render info width height)]
    (-> (str (or overlay preview) queue approval
             (when working (str (.toAnsi working) "\n"))
             (when header (str (.toAnsi header) "\n" (.toAnsi footer) "\n"))
             (style ui "1;32" (if (:direct? info) "clj › " "› ")))
        (str/replace "%" "%%"))))

(defn refresh! [{:keys [^LineReaderImpl input]}]
  ;; Widget calls acquire JLine's lock before touching either the buffer or
  ;; Display. A read can end between isReading and callWidget; the next read
  ;; always paints the current state in CALLBACK_INIT.
  (when (.isReading input)
    (try (.callWidget input "parensail-refresh")
         (catch IllegalStateException e (when (.isReading input) (throw e))))))

(defn- layout [ui opened]
  (let [cols (width ui)
        height (.getHeight ^Terminal (:terminal ui))
        {:keys [lines]} (approval-view @(:activity ui) cols height)]
    (pager/layout opened cols (panel-height height lines))))

(defn browse! [ui heading body]
  (reset! (:inspector ui) (layout ui (pager/document heading body)))
  (refresh! ui))

(defn inspect! [{:keys [inspector activity ^Terminal terminal] :as ui} cells action]
  (let [current @inspector
        page? (and (not current) (:approval @activity) (#{:back :forward} action))]
    (when (or page? (= action :inspect) (and current (#{:back :forward :older :newer :accept :escape} action)))
      (cond
        page? (swap! activity (fn [{:keys [approval] :as state}]
                                (if approval
                                  (assoc state :approval (pager/move (approval/layout approval (width ui) (.getHeight terminal)) action))
                                  state)))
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

(defn await-approval! [ui {:keys [decision] :as request}]
  ;; Freeze elapsed work while consent is pending, including inside a cell.
  (let [paused (System/nanoTime)
        panel (approval/layout (approval/panel request) (width ui) (.getHeight ^Terminal (:terminal ui)))
        [before] (swap-vals! (:activity ui)
                             #(when % (assoc % :paused paused :phase (:heading panel) :approval panel :progress nil)))]
    (try
      (refresh! ui)
      @decision
      (finally
        (swap! (:activity ui)
               #(when % (-> % (dissoc :paused :approval) (assoc :phase (:phase before))
                            (update :started + (- (System/nanoTime) paused)))))
        (refresh! ui)))))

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

(defn echo! [ui line]
  (if-let [screen (:screen ui)]
    (do (screen/append! screen :user line) (refresh! ui))
    (let [cols (max 2 (- (width ui) 3))
          rows (markdown/text-lines line cols)
          preview (if (> (count rows) 6)
                    (concat (take 3 rows) [(str "… " (- (count rows) 4) " lines")] [(last rows)]) rows)]
      (print! ui (str (style ui "1;32" "› ") (str/join "\n  " preview))))))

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
      (catch EndOfFileException _ nil)
      (catch IllegalStateException e
        ;; JLine closes its PTY on JVM shutdown. A read already in progress
        ;; cannot restore attributes on the closed terminal a second time.
        (if (and (:active ui) (nil? @(:active ui))) ::closed (throw e))))))

(defn- render [ui source]
  (markdown/render source (min 108 (width ui)) (:color? ui)))

(defn answer! [ui source]
  (when-not (str/blank? source)
    (if-let [screen (:screen ui)]
      (do (screen/append! screen :markdown source) (refresh! ui))
      (print! ui (render ui source)))))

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
  [{:keys [^LineReaderImpl input prompt ^Terminal terminal screen] :as ui}]
  (let [tail (StringBuilder.)
        body (when screen (StringBuilder.))
        printed? (volatile! false)
        drawn (volatile! 0)
        newline? (volatile! false)]
    (fn [^String chunk]
      (when chunk
        (.append tail chunk)
        (when body (.append ^StringBuilder body chunk))
        (when (.contains chunk "\n") (vreset! newline? true)))
      (let [now (System/nanoTime)]
        (when (or (nil? chunk) (> (- now @drawn) 45000000))
          (vreset! drawn now)
          (let [source (str tail)
                cut (cond (nil? chunk) (count source) @newline? (markdown/boundary source) :else 0)
                block (when (pos? cut) (not-empty (subs source 0 cut)))
                _ (vreset! newline? false)
                _ (.delete tail 0 cut)
                rows (max 1 (if screen (.getHeight terminal) (min 8 (quot (.getHeight terminal) 2))))
                preview (when (pos? (.length tail))
                          (some->> (assistant-block ui (str tail) (not (or @printed? block)))
                                   str/split-lines (take-last rows) (str/join "\n")))]
            (reset! prompt (when (seq preview) (str (when (or @printed? block) "\n") preview "\n")))
            (if screen
              (do
                (when block (screen/append! screen (if @printed? :continuation :reply) block))
                (when (nil? chunk) (reset! (:reply screen) (str body)))
                (refresh! ui))
              (if-let [text (when block (assistant-block ui block (not @printed?)))]
                (do (.setPrompt input (composer ui)) (print! ui (str (when @printed? "\n") text)))
                (refresh! ui)))
            (when block (vreset! printed? true))))))))
