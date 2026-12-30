(ns parensail.ui.screen
  "Lays out one frame: conversation, status and draft. JLine owns the keymap and
  editing, on a terminal that has no output. The core paints the frame, so a
  frame is only rows of styled text and a cursor."
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.ui.draft :as draft]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.scrollback :as scroll]
            [parensail.ui.theme :as theme])
  (:import [org.jline.reader Buffer LineReader]
           [org.jline.reader.impl LineReaderImpl]
           [org.jline.terminal MouseEvent MouseEvent$Type Size Terminal]
           [org.jline.utils AttributedString]))

(defn open
  "The state of one screen. :paint! takes a frame, :print! finished text for the
  terminal's own scrollback in inline mode, :copy! text for the clipboard, and
  :defect! an error of this code. :repaint! takes nothing."
  [^Terminal terminal theme {:keys [paint! print! copy! repaint! defect! inline? mouse?]}]
  (let [width (max 1 (dec (.getWidth terminal)))]
    {:paint! paint! :print! print! :copy! copy! :repaint! (or repaint! (constantly nil))
     :defect! (or defect! #(throw ^Throwable %)) :inline? inline? :mouse? mouse?
     :size (volatile! nil) :height (volatile! 1)
     :history (atom (scroll/empty-view width theme)) :draft (volatile! nil) :caret (volatile! nil)
     :reply (atom nil) :notice (volatile! nil)
     ;; The page on screen, and the still copy of it that a drag selects from.
     :painted (volatile! nil) :selection (volatile! nil)}))

(defn begin-read!
  "Submitting input resumes live output. It also ends a drag whose release was
  not reported between two reads."
  [{:keys [selection]}]
  (vreset! selection nil))

(defn clear! [{:keys [history reply draft notice selection]}]
  (swap! history #(scroll/empty-view (:width %) (:theme %)))
  (reset! reply nil)
  (vreset! draft nil)
  (vreset! selection nil)
  (vreset! notice nil))

(defn append! [{:keys [history inline? print! size]} kind text]
  (if inline?
    ;; Each block goes straight to the terminal's own scrollback.
    (let [{:keys [width theme previous]} @history
          {:keys [rows]} (scroll/append (assoc (scroll/empty-view (if @size width 80) theme) :previous previous) kind text)]
      (swap! history assoc :previous kind)
      (print! (str/join "\n" (map theme/ansi rows))))
    (swap! history scroll/append kind text)))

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

(defn shortcut! [{:keys [screen inspector ^LineReader input]} action]
  (let [{:keys [draft history height reply notice selection inline? copy! repaint!]} screen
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
        (vreset! notice {:text (copy! text) :until (+ (System/nanoTime) 1800000000)}))
      (= action :repaint) (do (repaint!) true)
      ;; The terminal scrolls and searches its own text in inline mode.
      inline? nil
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

(defn recolor!
  "Lays out what is on screen again in other colors."
  [{:keys [history]} theme]
  (swap! history #(scroll/reflow % (:width %) theme)))

(defn- fit [^AttributedString row width]
  (if (> (.columnLength row) width) (.columnSubSequence row 0 width) row))

(defn- ansi-lines [s]
  (when (seq s) (mapv #(AttributedString/fromAnsi ^String % (int 4)) (str/split-lines s))))

(defn- size! [{:keys [size history selection]} ^Terminal terminal]
  (let [now (.getSize terminal)
        ^Size before @size]
    (when (not= now before)
      (vreset! size now)
      ;; Only the width moves text to other rows. A request for consent takes
      ;; some rows and must not lose the selection.
      (when-not (and before (= (.getColumns before) (.getColumns now)))
        (vreset! selection nil)
        (swap! history #(scroll/reflow % (max 1 (dec (.getColumns now))) (:theme %)))))
    now))

(defn- opening
  "The hint in an empty draft before the first message."
  [theme width menu]
  (theme/line theme [(theme/clip (if menu "Ask anything, or take a line above with ↑↓ and Enter" "Ask anything · / commands · @ files · ! shell · ( Clojure") width) :dim]))

(defn draw! [{:keys [screen ^Terminal terminal ^LineReaderImpl input]} menu
             {:keys [info preview overlay queue]}]
  (let [{:keys [history height draft notice painted selection paint! inline?]} screen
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
        theme (:theme latest)
        empty-draft? (zero? (.length (.getBuffer input)))
        view (if still (:view still) latest)
        ;; The mark shows before Enter whether the text is code or a message.
        marker (cond finding? "Find ❯ "
                     (or (:direct? info) (commands/form? (str (.getBuffer input)))) "λ "
                     :else "❯ ")
        prefix (theme/line theme [marker :accent])
        panel (when (and overlay (not finding?)) (ansi-lines overlay))
        extra (when-let [term (.getSearchTerm input)]
                (theme/line theme [(str "History  " (str/replace term #"[\p{C}]" " "))]))
        menu (when-not (or finding? extra overlay) menu)
        chrome (ribbon/render info w h)
        yellow #(theme/line theme ["  "] [% :warn])
        hint (when (:head view)
               (or (:text @notice)
                   (str "Alt+C copy · Esc clear"
                        (when-not (and (identical? (:rows latest) (:rows still)) (= preview (:preview still)))
                          " · new output below"))))
        ;; A selection neither adds nor removes the banner row, which would move
        ;; the text under the pointer. Without one, its hint covers the footer.
        banner? (if still (:banner? still) (boolean (or @notice finding? (and (not panel) (:top latest)))))
        rule (when (:rule chrome) [(:rule chrome)])
        below-draft (into [] cat [rule (when (:footer chrome) [(if (and hint (not banner?)) (yellow hint) (:footer chrome))])])
        air (when rule [AttributedString/EMPTY])
        reserved (+ (count panel) (if banner? 1 0) (count below-draft))
        available (max 0 (- h reserved 1))
        dock (into [] cat [(when (:working chrome) air) (when (:working chrome) [(:working chrome)]) air
                           (ansi-lines queue) menu (when extra [extra]) rule])
        dock (take-last available dock)
        ;; The pager advances by a full page. Never hide part of one behind
        ;; the draft: scroll the editable area around its caret instead.
        limit (max 1 (min (quot h 2) (- h reserved (count dock))))
        {:keys [rows x y caret]} (draft/layout input w limit prefix)
        _ (vreset! (:caret screen) caret)
        rows (if (and empty-draft? (or menu (and (empty? (:rows latest)) (not (:previous latest)))) (not finding?) (:footer chrome))
               [(theme/line theme [prefix] [(opening theme (- w 2) menu)])]
               rows)
        room (max 0 (- h (count rows) (count dock) (count below-draft)))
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
        frame (concat (when-not inline? (repeat (- space (count body)) AttributedString/EMPTY)) body
                      (when (and (pos? room) banner) [(yellow banner)])
                      dock rows below-draft)]
    (paint! {:rows (mapv #(theme/ansi (fit % w)) frame)
             ;; Counted from the last row, so it holds when the core adds rows.
             :cursor [(min w x) (+ (count below-draft) (- (count rows) y 1))]
             ;; The rows that stay at the bottom. A request appears above them.
             :dock (+ (count dock) (count rows) (count below-draft))
             :draft (when-not finding? (str (.getBuffer input)))})))
