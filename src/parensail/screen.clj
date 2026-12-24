(ns parensail.screen
  "JLine owns the keymap and editing. A single Display owns the alternate
  screen, including the draft. All painting runs under the reader's lock."
  (:require [clojure.string :as str]
            [parensail.draft :as draft]
            [parensail.ribbon :as ribbon]
            [parensail.scrollback :as scroll])
  (:import [java.nio.charset StandardCharsets]
           [java.util Base64]
           [org.jline.reader Buffer LineReader]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal MouseEvent MouseEvent$Type Terminal Terminal$MouseTracking]
           [org.jline.utils AttributedString AttributedStyle Display InfoCmp$Capability]))

(defn supported? [^Terminal terminal]
  (every? #(.getStringCapability terminal %)
          [InfoCmp$Capability/enter_ca_mode InfoCmp$Capability/exit_ca_mode
           InfoCmp$Capability/cursor_address InfoCmp$Capability/clear_screen]))

(defn open [^Terminal terminal color?]
  (let [width (max 1 (dec (.getWidth terminal)))]
    {:display (Display. terminal true) :size (volatile! nil) :height (volatile! 1)
     :history (atom (scroll/empty-view width color?)) :draft (volatile! nil) :caret (volatile! nil)
     :reply (atom nil) :notice (volatile! nil)
     ;; The page on screen, and the still copy of it that a drag selects from.
     :painted (volatile! nil) :selection (volatile! nil) :left? (volatile! false)}))

(defn enter! [^Terminal terminal]
  (.puts terminal InfoCmp$Capability/enter_ca_mode (object-array 0))
  ;; Native selection needs mouse reports off, also after another program died
  ;; with them on. Terminals then send wheel turns as arrow keys here, which
  ;; would replace the draft with old prompts. Save that setting and stop it.
  (.trackMouse terminal Terminal$MouseTracking/Off)
  (.write (.writer terminal) "\033[?1007s\033[?1007l")
  (.flush terminal))

(defn track!
  "Start opt-in mouse reports for one read. JLine stops them after each read."
  [{:keys [mouse? selection left? display]} ^Terminal terminal]
  ;; Submitting input resumes live output. It also ends a drag whose release
  ;; was not reported between two reads.
  (vreset! selection nil)
  (when mouse?
    (locking display
      (when-not @left? (.trackMouse terminal Terminal$MouseTracking/Button)))))

(defn leave! [{:keys [left? display]} ^Terminal terminal]
  ;; On SIGTERM this runs beside the reader and the ticker. Nothing may paint
  ;; on the shell's screen or restart mouse reports afterwards.
  (locking display
    (vreset! left? true)
    (.trackMouse terminal Terminal$MouseTracking/Off)
    ;; Without support for saved modes, "on" is the default in such terminals.
    (.write (.writer terminal) "\033[?2004l\033[?1007h\033[?1007r")
    (.puts terminal InfoCmp$Capability/keypad_local (object-array 0))
    (.puts terminal InfoCmp$Capability/exit_ca_mode (object-array 0))
    (.flush terminal)))

(defn clear! [{:keys [history reply draft notice selection]}]
  (swap! history #(scroll/empty-view (:width %) (:color? %)))
  (reset! reply nil)
  (vreset! draft nil)
  (vreset! selection nil)
  (vreset! notice nil))

(defn append! [{:keys [history]} kind text]
  (swap! history scroll/append kind text))

(defn- copy! [^Terminal terminal s]
  ;; OSC 52 is a write request, not a read. No clipboard process, no clipboard
  ;; access on the model's behalf, and no terminal commands embedded in text.
  ;; A raw reply can hold escapes that would end a bracketed paste in a shell.
  (if (str/blank? s)
    "Nothing to copy"
    (let [^String s (str/replace s #"[\p{Cc}&&[^\n\t]]|[\u202a-\u202e\u2066-\u2069]" "")
          bytes (.getBytes s StandardCharsets/UTF_8)]
      (if (> (alength bytes) 74000)
        "Too long for terminal copy"
        (do (.write (.writer terminal) (str "\033]52;c;" (.encodeToString (Base64/getEncoder) bytes) "\007"))
            (.flush terminal)
            "Copy sent to terminal")))))

(defn point!
  "Left button: a drag selects text, a click clears the selection."
  [{:keys [screen]} ^MouseEvent event]
  (let [{:keys [selection painted notice]} screen
        {:keys [view n space tail kind source]} @painted
        type (.getType event)
        point [(.getX event) (.getY event)]
        at (fn [{:keys [view]}] (apply scroll/locate view space point))
        extend (fn [{:keys [view origin] :as held}]
                 (let [{:keys [cell]} (at held)]
                   (cond-> held
                     (and cell (or (:head view) (not= point origin))) (assoc-in [:view :head] cell))))]
    (vreset! notice nil)
    (cond
      ;; JLine reports the first motion after a wheel turn as a new press.
      (:held? @selection)
      (let [{:keys [view] :as held} (vswap! selection extend)]
        (when (= type MouseEvent$Type/Released)
          (vreset! selection (when (:head view) (assoc held :held? false)))))
      (= type MouseEvent$Type/Pressed)
      (let [page (or @selection (assoc source :view (scroll/freeze view n tail kind)))
            {:keys [cell inside?]} (at page)]
        (vreset! selection (when inside?
                             (-> page (assoc :held? true :origin point)
                                 (update :view assoc :anchor cell :head nil))))))))

(defn- scroll-selection! [{:keys [selection history height]} action]
  (let [{:keys [view]} (vswap! selection update :view scroll/move action @height)]
    ;; Keep the reading position for Esc, unless old rows expired meanwhile.
    (swap! history #(cond-> % (identical? (first (:rows %)) (first (:rows view))) (assoc :top (:top view))))))

(defn shortcut! [{:keys [screen inspector ^LineReader input ^Terminal terminal]} action]
  (let [{:keys [draft history height reply notice selection ^Display display]} screen
        buf (.getBuffer input)
        jump! #(swap! history scroll/move % @height)]
    (vreset! notice nil)
    (when (or (#{:live :search} action)
              (and @draft (not (#{:copy :escape :repaint} action))))
      (vreset! selection nil))
    (cond
      (= action :copy)
      (let [match (scroll/hit @history)
            text (cond (:head (:view @selection)) (scroll/selected (:view @selection))
                       match (str (nth (:rows @history) match))
                       @draft nil
                       @inspector (:text @inspector)
                       :else @reply)]
        (vreset! notice {:text (copy! terminal text) :until (+ (System/nanoTime) 1800000000)}))
      (= action :repaint) (do (.clear display) true)
      (and @selection (= action :escape)) (do (vreset! selection nil) true)
      (and @selection (#{:back :forward :up :down} action)) (scroll-selection! screen action)
      @draft
      (case action
        (:accept :escape :interrupt) (do (.copyFrom buf ^Buffer @draft)
                                         (vreset! draft nil)
                                         (jump! (if (= action :accept) :accept :cancel)) true)
        (:older :newer :back :forward :up :down :search) (do (jump! (if (= action :search) :older action)) true)
        nil)
      (= action :search) (do (vreset! draft (.copy buf))
                             (.clear buf)
                             (swap! history scroll/search ""))
      (#{:back :forward :up :down :live} action) (jump! action)
      (and (= action :escape) (:top @history)) (jump! :live)
      :else nil)))

(defn- line [^String text style color?]
  (AttributedString. text ^AttributedStyle (if color? style AttributedStyle/DEFAULT)))

(defn- fit [^AttributedString row width]
  (if (> (.columnLength row) width) (.columnSubSequence row 0 width) row))

(defn- ansi-lines [s]
  (when (seq s) (mapv #(AttributedString/fromAnsi ^String % (int 4)) (str/split-lines s))))

(defn- size! [{:keys [^Display display size history selection]} ^Terminal terminal]
  (let [now (.getSize terminal)]
    (when (not= now @size)
      (vreset! size now)
      (vreset! selection nil)
      (.resize display now)
      (.clear display)
      (swap! history scroll/reflow (max 1 (dec (.getColumns now)))))
    now))

(defn draw! [{:keys [screen color? ^Terminal terminal ^LineReaderImpl input]} menu
             {:keys [info preview overlay approval queue]}]
  (let [{:keys [history height ^Display display draft notice painted selection left?]} screen
        size (size! screen terminal)
        w (max 1 (dec (.getColumns size)))
        h (max 1 (.getRows size))
        finding? (some? @draft)
        query (when finding? (str (.getBuffer input)))
        _ (when (and finding? (not= query (get-in @history [:search :query])))
            (vreset! selection nil)
            (swap! history scroll/search query))
        ;; Copy must never return text that a panel now covers.
        _ (when (and @selection (not= overlay (:overlay @selection))) (vreset! selection nil))
        still @selection
        latest @history
        view (if still (:view still) latest)
        marker (cond finding? "Find › " (:direct? info) "clj › " :else "› ")
        prefix (line marker (.bold (.foreground AttributedStyle/DEFAULT AttributedStyle/GREEN)) color?)
        consent (ansi-lines approval)
        panel (when (and overlay (not finding?)) (ansi-lines overlay))
        extra (when-let [term (.getSearchTerm input)]
                (line (str "History  " (str/replace term #"[\p{C}]" " ")) AttributedStyle/DEFAULT color?))
        menu (when-not (or finding? extra overlay approval) menu)
        chrome (ribbon/render info w h)
        yellow #(line % (.foreground AttributedStyle/DEFAULT AttributedStyle/YELLOW) color?)
        hint (when (:head view)
               (or (:text @notice)
                   (str "Alt+C copy · Esc clear"
                        (when-not (and (identical? (:rows latest) (:rows still)) (= preview (:preview still)))
                          " · new output below"))))
        ;; A selection neither adds nor removes the banner row, which would move
        ;; the text under the pointer. Without one, its hint covers the footer.
        banner? (if still (:banner? still) (boolean (or @notice finding? (and (not panel) (:top latest)))))
        prompt (cond-> []
                 (:working chrome) (conj (:working chrome))
                 (:header chrome) (conj (:header chrome) (if (and hint (not banner?)) (yellow hint) (:footer chrome))))
        reserved (+ (count consent) (count panel) (if banner? 1 0))
        available (max 0 (- h reserved 1))
        prompt (if (and approval (> (count prompt) available)) [] prompt)
        dock (into [] cat [(ansi-lines queue) menu (when extra [extra]) prompt])
        dock (take-last available dock)
        ;; The pager advances by a full page. Never hide part of one behind
        ;; the draft: scroll the editable area around its caret instead.
        limit (max 1 (min (quot h 2) (- h reserved (count dock))))
        {:keys [rows x y caret]} (draft/layout input w limit prefix)
        _ (vreset! (:caret screen) caret)
        dock (if approval (concat consent dock) dock)
        room (max 0 (- h (count rows) (count dock)))
        tail (when-not still (or panel (when-not (or finding? (:top latest)) (ansi-lines preview))))
        space (max 0 (- room (if banner? 1 0)))
        n (max 0 (- space (count tail)))
        ;; Navigate against the live viewport. The scroll indicator temporarily
        ;; covers one row; it must not change the point at which we rejoin it.
        _ (vreset! height room)
        {:keys [lines below matches]} (scroll/visible view n)
        _ (vreset! painted {:view view :n n :space space :tail tail :kind (if panel :panel :reply)
                            :source {:rows (:rows latest) :overlay overlay :preview preview :banner? banner?}})
        content (concat lines tail)
        banner (when banner?
                 (or hint (:text @notice)
                     (when finding? (str "Find  " matches "   ↑ ↓   Enter · Esc"))
                     (if (:top view) (str "↓ " below (if (= 1 below) " line" " lines") "   Esc to follow") "")))
        body (take-last space content)
        frame (concat (repeat (- space (count body)) AttributedString/EMPTY) body
                      (when (and (pos? room) banner) [(yellow banner)])
                      dock rows)
        cursor (.cursorPos size (+ (- h (count rows)) y) (min w x))]
    (locking display
      (when-not @left? (.update display (mapv #(fit % w) frame) (int cursor))))))
