(ns parensail.scrollback
  "One terminal session's bounded display history. The journal, not this view,
  is authoritative. Ordinary keystrokes never parse old Markdown or rewrap it."
  (:require [clojure.string :as str]
            [parensail.markdown :as markdown])
  (:import [java.util.regex Pattern]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(defn empty-view [width color?]
  {:width width :color? color? :blocks [] :rows [] :chars 0})

(defn- indent [kind]
  (case kind (:user :reply :continuation) 2 :panel 4 0))

(defn- lines [{:keys [width color?]} {:keys [kind text]}]
  (let [indent (indent kind)
        room (max 1 (- width indent))
        body (case kind
               (:reply :continuation :markdown) (markdown/render text (min 108 room) color?)
               :user (str/join "\n" (markdown/text-lines text room))
               text)
        styled (AttributedString/fromAnsi ^String body (int 4))
        rows (.columnSplitLength styled (int room))]
    (if (zero? indent)
      rows
      (let [user? (= :user kind)
            mark (case kind :user "› " :reply "• " "  ")
            style (if color?
                    (.bold (.foreground AttributedStyle/DEFAULT (if user? AttributedStyle/GREEN AttributedStyle/CYAN)))
                    AttributedStyle/DEFAULT)]
        (map-indexed (fn [i ^AttributedString row]
                       (-> (AttributedStringBuilder.)
                           (.append (if (zero? i) mark "  ") style)
                           (.append row) .toAttributedString)) rows)))))

(defn- append-block [{:keys [rows] :as view} {:keys [text] :as block}]
  (let [space? (and (seq rows) (#{:user :reply :continuation} (:kind block)))]
    (-> view
        (update :blocks conj (assoc block :start (count rows)))
        (update :rows #(into (cond-> % space? (conj AttributedString/EMPTY)) (lines view block)))
        (update :chars + (count text)))))

(defn- match-rows [rows query]
  (when-not (str/blank? query)
    (let [p (Pattern/compile query (bit-or Pattern/LITERAL Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE))]
      (into [] (keep-indexed (fn [i row] (when (.find (.matcher p ^CharSequence row)) i))) rows))))

(defn search [view query]
  (let [hits (match-rows (:rows view) query)]
    (assoc view :search {:query query :hits hits :index (dec (count hits))})))

(defn- trim-history [{:keys [blocks rows chars top search] :as view}]
  ;; Amortize eviction, and actually release the old vectors and their contents.
  (if (and (> (count blocks) 1) (or (> (count blocks) 1024) (> chars 524288) (> (count rows) 12000)))
    (let [n (max 1 (quot (count blocks) 4))
          cut (:start (nth blocks n))
          moved (-> view
                    (assoc :blocks (into [] (map #(update % :start - cut)) (drop n blocks))
                           :rows (into [] (subvec rows cut))
                           :top (when top (max 0 (- top cut))))
                    (update :chars - (reduce + (map #(count (:text %)) (take n blocks)))))]
      (recur (cond-> moved search (parensail.scrollback/search (:query search)))))
    view))

(defn append [view kind text]
  (trim-history (append-block view {:kind kind :text text})))

(defn reflow [{:keys [blocks top color? search] :as view} width]
  (if (= width (:width view))
    view
    (let [next-view (reduce append-block (empty-view width color?) blocks)
          anchor (when top (count (take-while #(<= (:start %) top) blocks)))
          position (when (and anchor (pos? anchor))
                     (let [i (dec anchor)
                           start (:start (nth (:blocks next-view) i))
                           end (or (:start (get (:blocks next-view) anchor)) (count (:rows next-view)))]
                       (min (dec end) (+ start (- top (:start (nth blocks i)))))))]
      (trim-history (cond-> (assoc next-view :top position)
                      search (parensail.scrollback/search (:query search)))))))

(defn hit [{{:keys [hits index]} :search}]
  (when (seq hits) (get hits index)))

(defn- start [{:keys [rows top] :as view} height]
  (let [end (max 0 (- (count rows) height))]
    (if-let [row (hit view)]
      (max 0 (min end (- row (quot height 2))))
      (min end (or top end)))))

(defn move [{:keys [rows search] :as view} action height]
  (let [height (max 1 height)
        step (max 1 (dec height))
        delta (case action :back (- step) :forward step :up -3 :down 3 0)]
    (cond
      (= action :cancel) (dissoc view :search)
      (= action :accept) (let [p (start view height)]
                           (cond-> (dissoc view :search)
                             (hit view) (assoc :top (when (< p (- (count rows) height)) p))))
      search (let [n (count (:hits search))]
               (if (zero? n) view
                   (update-in view [:search :index] #(mod (+ % (if (#{:older :back :up} action) -1 1)) n))))
      (= action :live) (assoc view :top nil)
      :else (let [p (max 0 (+ (start view height) delta))]
              (assoc view :top (when (< p (- (count rows) height)) p))))))

(defn- page [{:keys [rows] :as view} height]
  (let [from (start view height)]
    [from (min (count rows) (+ from height))]))

(defn freeze
  "A still copy of one painted page. Output that arrives during a selection
  cannot move or replace the text under it. The tail is a live preview (:reply)
  or an open panel (:panel), painted below height rows of history."
  [{:keys [rows blocks] :as view} height tail kind]
  (let [[from to] (page view height)]
    (if (empty? tail)
      {:rows rows :blocks blocks :top (when (< to (count rows)) from)}
      {:rows (into (subvec rows 0 to) tail)
       ;; A panel's first row is its heading, without a gutter.
       :blocks (cond-> (filterv #(< (:start %) to) blocks)
                 (= :panel kind) (conj {:kind :heading :start to} {:kind :panel :start (inc to)})
                 (not= :panel kind) (conj {:kind kind :start to}))})))

(defn locate
  "The [row column] at a line of the bottom-aligned page. Above or below the
  page is the nearest end of its text; inside? tells them apart."
  [view height x y]
  (let [[from to] (page view height)
        row (- (+ y to) height)]
    (cond
      (<= to from) nil
      (< row from) {:cell [from 0]}
      (>= row to) {:cell [(dec to) Integer/MAX_VALUE]}
      :else {:cell [row (max 0 x)] :inside? true})))

(defn- prefix ^AttributedString [^AttributedString row column]
  (.columnSubSequence row 0 (int column)))

(defn- span
  "Selected UTF-16 offsets of a row, without the gutter that the display added.
  Both end cells are included, and a wide character is never split."
  [{:keys [blocks anchor head]} i ^AttributedString row]
  (when head
    (let [[[first-row left] [last-row right]] (sort [anchor head])]
      (when (<= first-row i last-row)
        (let [width (.columnLength row)
              gutter (indent (:kind (last (take-while #(<= (:start %) i) blocks))))
              left (min width (max gutter (if (= i first-row) left 0)))
              right (if (= i last-row) (min width (inc right)) width)
              start (.length (prefix row left))
              whole (prefix row right)
              end (if (< (.columnLength whole) right) (.length (prefix row (inc right))) (.length whole))]
          (when (< start end) [start end]))))))

(defn selected
  "Exactly the highlighted text, without trailing padding."
  [{:keys [rows anchor head] :as view}]
  (when head
    (let [[[from] [to]] (sort [anchor head])]
      (str/join "\n" (map (fn [i]
                            (let [^AttributedString row (nth rows i)
                                  [start end] (span view i row)]
                              (if start (str/trimr (str (.subSequence row (int start) (int end)))) "")))
                          (range from (inc to)))))))

(defn- highlight [view i ^AttributedString row]
  (if-let [[start end] (span view i row)]
    (-> (AttributedStringBuilder.)
        (.append (.subSequence row 0 (int start)))
        (.append (str (.subSequence row (int start) (int end))) AttributedStyle/INVERSE)
        (.append (.subSequence row (int end) (.length row))) .toAttributedString)
    row))

(defn visible [{:keys [rows search head] :as view} height]
  (let [[from to] (page view height)
        shown (subvec rows from to)
        index (hit view)]
    {:lines (cond
              head (into [] (map-indexed (fn [i row] (highlight view (+ from i) row))) shown)
              (and index (<= from index) (< index to))
              (assoc shown (- index from) (AttributedString. (str (nth rows index)) AttributedStyle/INVERSE))
              :else shown)
     :below (- (count rows) to)
     :matches (when search (str (inc (:index search)) "/" (count (:hits search))))}))
