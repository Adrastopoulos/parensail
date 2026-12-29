(ns parensail.ui.scrollback
  "One terminal session's bounded display history. The journal, not this view,
  is authoritative. Ordinary keystrokes never parse old Markdown or rewrap it."
  (:require [clojure.string :as str]
            [parensail.ui.block :as block])
  (:import [java.util.regex Pattern]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(defn empty-view
  "A view without rows. Its :previous is the kind of a block that was printed before."
  [width theme]
  {:width width :theme theme :blocks [] :rows [] :chars 0})

(defn- size [body]
  (if (string? body) (count body) 400))

(defn- append-block [{:keys [rows blocks previous width theme] :as view} {:keys [kind text] :as block}]
  (let [space? (block/apart? (or (:kind (peek blocks)) previous) kind)]
    (-> view
        (update :blocks conj (assoc block :start (count rows)))
        (update :rows #(into (cond-> % space? (conj AttributedString/EMPTY)) (block/rows kind text width theme)))
        (update :chars + (size text)))))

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
                    (update :chars - (reduce + (map (comp size :text) (take n blocks)))))]
      (recur (cond-> moved search (parensail.ui.scrollback/search (:query search)))))
    view))

(defn append
  "Adds a block. Text is a string, or the data of a step or a change."
  [view kind text]
  (trim-history (append-block view {:kind kind :text text})))

(defn reflow [{:keys [blocks top search] :as view} width theme]
  (if (and (= width (:width view)) (= theme (:theme view)))
    view
    (let [next-view (reduce append-block (empty-view width theme) blocks)
          anchor (when top (count (take-while #(<= (:start %) top) blocks)))
          position (when (and anchor (pos? anchor))
                     (let [i (dec anchor)
                           start (:start (nth (:blocks next-view) i))
                           end (or (:start (get (:blocks next-view) anchor)) (count (:rows next-view)))]
                       (min (dec end) (+ start (- top (:start (nth blocks i)))))))]
      (trim-history (cond-> (assoc next-view :top position)
                      search (parensail.ui.scrollback/search (:query search)))))))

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
              gutter (block/gutter (:kind (last (take-while #(<= (:start %) i) blocks))))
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
