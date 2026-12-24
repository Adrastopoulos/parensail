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
           [org.jline.terminal Terminal Terminal$MouseTracking]
           [org.jline.utils AttributedString AttributedStyle Display InfoCmp$Capability]))

(defn supported? [^Terminal terminal]
  (every? #(.getStringCapability terminal %)
          [InfoCmp$Capability/enter_ca_mode InfoCmp$Capability/exit_ca_mode
           InfoCmp$Capability/cursor_address InfoCmp$Capability/clear_screen]))

(defn open [^Terminal terminal color?]
  (let [width (max 1 (dec (.getWidth terminal)))]
    {:display (Display. terminal true) :size (volatile! nil) :height (volatile! 1)
     :history (atom (scroll/empty-view width color?)) :draft (volatile! nil) :caret (volatile! nil)
     :reply (atom nil) :notice (volatile! nil)}))

(defn enter! [^Terminal terminal]
  (.puts terminal InfoCmp$Capability/enter_ca_mode (object-array 0))
  (.flush terminal))

(defn leave! [^Terminal terminal]
  (.trackMouse terminal Terminal$MouseTracking/Off)
  (.write (.writer terminal) "\033[?2004l")
  (.puts terminal InfoCmp$Capability/keypad_local (object-array 0))
  (.puts terminal InfoCmp$Capability/exit_ca_mode (object-array 0))
  (.flush terminal))

(defn clear! [{:keys [history reply draft notice]}]
  (swap! history #(scroll/empty-view (:width %) (:color? %)))
  (reset! reply nil)
  (vreset! draft nil)
  (vreset! notice nil))

(defn append! [{:keys [history]} kind text]
  (swap! history scroll/append kind text))

(defn- copy! [^Terminal terminal ^String s]
  ;; OSC 52 is a write request, not a read. No clipboard process, no clipboard
  ;; access on the model's behalf, and no terminal commands embedded in text.
  (if (str/blank? s)
    "Nothing to copy"
    (let [bytes (.getBytes s StandardCharsets/UTF_8)]
      (if (> (alength bytes) 74000)
        "Too long for terminal copy"
        (do (.write (.writer terminal) (str "\033]52;c;" (.encodeToString (Base64/getEncoder) bytes) "\007"))
            (.flush terminal)
            "Copy sent to terminal")))))

(defn shortcut! [{:keys [screen inspector ^LineReader input ^Terminal terminal]} action]
  (let [{:keys [draft history height reply notice ^Display display]} screen
        buf (.getBuffer input)
        jump! #(swap! history scroll/move % @height)]
    (vreset! notice nil)
    (cond
      (= action :copy)
      (let [match (scroll/hit @history)
            text (cond match (str (nth (:rows @history) match))
                       @draft nil
                       @inspector (:text @inspector)
                       :else @reply)]
        (vreset! notice {:text (copy! terminal text) :until (+ (System/nanoTime) 1800000000)}))
      (= action :repaint) (do (.clear display) true)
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

(defn- size! [{:keys [^Display display size history]} ^Terminal terminal]
  (let [now (.getSize terminal)]
    (when (not= now @size)
      (vreset! size now)
      (.resize display now)
      (.clear display)
      (swap! history scroll/reflow (max 1 (dec (.getColumns now)))))
    now))

(defn draw! [{:keys [screen color? ^Terminal terminal ^LineReaderImpl input]} menu
             {:keys [info preview overlay approval queue]}]
  (let [{:keys [history height ^Display display draft notice]} screen
        size (size! screen terminal)
        w (max 1 (dec (.getColumns size)))
        h (max 1 (.getRows size))
        finding? (some? @draft)
        query (when finding? (str (.getBuffer input)))
        _ (when (and finding? (not= query (get-in @history [:search :query]))) (swap! history scroll/search query))
        marker (cond finding? "Find › " (:direct? info) "clj › " :else "› ")
        prefix (line marker (.bold (.foreground AttributedStyle/DEFAULT AttributedStyle/GREEN)) color?)
        consent (ansi-lines approval)
        panel (when (and overlay (not finding?)) (ansi-lines overlay))
        extra (when-let [term (.getSearchTerm input)]
                (line (str "History  " (str/replace term #"[\p{C}]" " ")) AttributedStyle/DEFAULT color?))
        menu (when-not (or finding? extra overlay approval) menu)
        chrome (ribbon/render info w h)
        prompt (cond-> []
                 (:working chrome) (conj (:working chrome))
                 (:header chrome) (conj (:header chrome) (:footer chrome)))
        banner? (or @notice finding? (and (not panel) (:top @history)))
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
        tail (or panel (when-not (or finding? (:top @history)) (ansi-lines preview)))
        space (max 0 (- room (if banner? 1 0)))
        n (max 0 (- space (count tail)))
        ;; Navigate against the live viewport. The scroll indicator temporarily
        ;; covers one row; it must not change the point at which we rejoin it.
        _ (vreset! height room)
        {:keys [lines below matches]} (scroll/visible @history n)
        content (concat lines tail)
        banner (or (:text @notice) (when finding? (str "Find  " matches "   ↑ ↓   Enter · Esc"))
                   (when (and (not panel) (:top @history)) (str "↓ " below (if (= 1 below) " line" " lines") "   Esc to follow")))
        body (take-last space content)
        frame (concat (repeat (- space (count body)) AttributedString/EMPTY) body
                      (when (and (pos? room) banner) [(line banner (.foreground AttributedStyle/DEFAULT AttributedStyle/YELLOW) color?)])
                      dock rows)
        cursor (.cursorPos size (+ (- h (count rows)) y) (min w x))]
    (.update display (mapv #(fit % w) frame) (int cursor))))
