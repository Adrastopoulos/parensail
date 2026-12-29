(ns parensail.workspace.authorship
  "Whose lines the uncommitted changes of a text file are. A record has the text as
  it was last seen, the owners of each line, and what is gone from the committed
  text. Known writes are certain. Everything else that changed belongs to somebody
  else, unless it has the same words in the same order: then a formatter ran, and
  each line keeps the owners of its words.

  The owners of a line are a set: empty for committed text, :me for our writes,
  :other for those of anybody else, and :format for committed text in a new layout.
  A line with several owners is one that nobody can assign."
  (:require [clojure.string :as str])
  (:import [java.util Arrays HashMap]))

(defn lines
  "The lines of a text with their ends, so that the text can be put together again."
  [^String text]
  (loop [from 0, found (transient [])]
    (let [end (.indexOf text "\n" (int from))]
      (cond (not (neg? end)) (recur (inc end) (conj! found (.substring text from (inc end))))
            (< from (count text)) (persistent! (conj! found (.substring text from)))
            :else (persistent! found)))))

;; Comparison

(def ^:private effort "The differences up to which two sequences are compared. Beyond it, all between their equal ends counts as replaced." 2000)

(defn- numbers
  "Equal values get equal numbers, so that a comparison is fast."
  [& sequences]
  (let [known (HashMap.)]
    (mapv (fn [values] (int-array (map #(or (.get known %) (let [n (.size known)] (.put known % n) n)) values))) sequences)))

(defn- middle-matches
  "Myers' algorithm for the shortest edit between a[from-a, to-a) and b[from-b, to-b)."
  [^ints a ^ints b from-a to-a from-b to-b]
  (let [from-a (int from-a), from-b (int from-b)
        n (- (int to-a) from-a), m (- (int to-b) from-b)
        limit (int (min (+ n m) (long effort)))
        width (+ 2 limit)
        reach (int-array (inc (* 2 width)))
        down? (fn [^ints reach d k] (or (= k (- d)) (and (not= k d) (< (aget reach (int (+ width (dec k)))) (aget reach (int (+ width (inc k))))))))
        trace (loop [d 0, trace []]
                (when (<= d limit)
                  (let [trace (conj trace (Arrays/copyOf reach (alength reach)))
                        done? (loop [k (- d)]
                                (when (<= k d)
                                  (let [x (if (down? reach d k) (aget reach (int (+ width (inc k)))) (inc (aget reach (int (+ width (dec k))))))
                                        x (loop [x (int x)]
                                            (let [y (- x k)]
                                              (if (and (< x n) (< y m) (= (aget a (int (+ from-a x))) (aget b (int (+ from-b y)))))
                                                (recur (inc x))
                                                x)))]
                                    (aset reach (int (+ width k)) (int x))
                                    (if (and (>= x n) (>= (- x k) m)) true (recur (+ k 2))))))]
                    (if done? trace (recur (inc d) trace)))))]
    (when trace
      (loop [d (dec (count trace)), x n, y m, found ()]
        (if (neg? d)
          found
          (let [^ints reach (nth trace d)
                k (- x y)
                before-k (if (down? reach d k) (inc k) (dec k))
                before-x (if (zero? d) 0 (aget reach (int (+ width before-k))))
                before-y (if (zero? d) 0 (- before-x before-k))
                [_ _ found] (loop [x x, y y, found found]
                              (if (and (> x before-x) (> y before-y))
                                (recur (dec x) (dec y) (cons [(+ from-a (dec x)) (+ from-b (dec y))] found))
                                [x y found]))]
            (if (zero? d) found (recur (dec d) before-x before-y found))))))))

(defn- matches
  "The pairs of positions with equal values, in order, for a small edit from a to b."
  [a b]
  (let [[^ints a ^ints b] (numbers a b)
        n (alength a), m (alength b)
        head (long (loop [i 0] (if (and (< i n) (< i m) (= (aget a i) (aget b i))) (recur (inc i)) i)))
        tail (long (loop [i 0] (if (and (< (+ head i) (min n m)) (= (aget a (- n i 1)) (aget b (- m i 1)))) (recur (inc i)) i)))]
    (concat (map #(vector % %) (range head))
            (middle-matches a b head (- n tail) head (- m tail))
            (map #(vector (+ (- n tail) %) (+ (- m tail) %)) (range tail)))))

(defn- blocks
  "The parts between matches, as [from-a to-a from-b to-b]."
  [pairs n m]
  (->> (concat [[-1 -1]] pairs [[n m]])
       (partition 2 1)
       (keep (fn [[[i j] [x y]]] (when (or (< (inc i) x) (< (inc j) y)) [(inc i) x (inc j) y])))))

(defn- same-ends [line] (str/replace line "\r\n" "\n"))

(defn- compare-lines [a b] (matches (map same-ends a) (map same-ends b)))

;; Words

(defn- tokens
  "The words and signs of a line. :soft? marks what a formatter adds or removes:
  separators, quotes, and a bracket that only opens or closes lines."
  [line]
  (let [found (re-seq #"[\p{L}\p{N}_]+|[^\s\p{L}\p{N}_]" line)
        final (dec (count found))]
    (map-indexed (fn [i text] {:text text :soft? (boolean (or (#{"," ";" "'" "\"" "`"} text)
                                                              (and (= "(" text) (= i final))
                                                              (and (= ")" text) (zero? i))))})
                 found)))

(defn- words [line] (map :text (remove :soft? (tokens line))))

(defn- alike
  "How much of two lines is the same, from 0 to 1."
  [a b]
  (let [a (tokens a), b (tokens b)
        total (+ (count a) (count b))]
    (if (zero? total) 0 (/ (* 2.0 (count (matches (map :text a) (map :text b)))) total))))

(defn- similar
  "Maps lines of a block to the line that most likely took their place, or
  returns nil for a block that is too large to compare."
  [a b [i x j y]]
  (when (<= (* (- x i) (- y j)) 2500)
    (into {} (for [old (range i x)
                   :let [[score new] (reduce (fn [best found] (if (> (first found) (first best)) found best)) [0 nil]
                                             (for [new (range j y)] [(alike (a old) (b new)) new]))]
                   :when (>= score 0.5)]
               [old new]))))

;; Steps

(defn blank
  "The record of a committed text, or of a file that no commit has, with nil."
  [text]
  (let [text (or text "")]
    {:text text :owners (vec (repeat (count (lines text)) #{})) :gone []}))

(defn- moved
  "Pairs of an old and a new line that have the same words elsewhere, for example
  after imports were sorted. Only words that are there once in each can tell."
  [a b blocks]
  (let [once (fn [lines ranges]
               (let [groups (group-by (comp vec words lines) (mapcat #(apply range %) ranges))]
                 (into {} (keep (fn [[key found]] (when (and (seq key) (= 1 (count found))) [key (first found)]))) groups)))
        old (once a (map #(subvec % 0 2) blocks))
        later (once b (map #(subvec % 2 4) blocks))]
    (into {} (keep (fn [[key i]] (when-let [j (later key)] [i j]))) old)))

(defn- others-block
  "What somebody else did to one block. Returns :owners of new lines and :places
  of old ones, which is where they went, and the :lost old lines."
  [{:keys [owners]} a b moves [i x j y]]
  (let [arrived (into {} (map (fn [[old new]] [new old])) moves)
        flat (fn [lines positions] (vec (for [n positions, token (tokens (lines n))] (assoc token :line n))))
        old (flat a (remove moves (range i x)))
        now (flat b (remove arrived (range j y)))
        pairs (matches (map :text old) (map :text now))
        unmatched (fn [tokens matched] (into #{} (keep-indexed (fn [n {:keys [soft? line]}] (when-not (or soft? (matched n)) line))) tokens))
        lost (unmatched old (into #{} (map first) pairs))
        added (unmatched now (into #{} (map second) pairs))
        sources (reduce (fn [found [o n]]
                          ;; A bracket alone does not tell where a line comes from.
                          (if (re-find #"[\p{L}\p{N}_]" (:text (old o)))
                            (update found (:line (now n)) (fnil conj #{}) (:line (old o)))
                            found))
                        {} pairs)
        edited? (boolean (or (seq lost) (seq added)))
        given-up? (some #(contains? (owners %) :me) lost)
        owner (fn [n]
                (cond
                  (arrived n) (let [before (owners (arrived n))] (if (empty? before) #{:format} before))
                  (sources n) (let [before (into #{} (mapcat owners) (sources n))]
                                (cond edited? (conj before :other)
                                      (empty? before) #{:format}
                                      :else before))
                  (added n) (if given-up? #{:me :other} #{:other})
                  :else nil))
        found (into {} (map (juxt identity owner)) (range j y))
        ;; A line without words, such as a bracket, goes with the one before it.
        filled (reduce (fn [found n]
                         (if (found n) found
                             (assoc found n (or (found (dec n)) (some found (range (inc n) y))
                                                (if (or edited? (= i x)) #{:other} #{:format})))))
                       found (range j y))]
    {:owners filled :lost lost
     :places (merge (select-keys moves (range i x))
                    (into {} (for [[n olds] (sort-by key > sources), o olds] [o n])))}))

(defn- my-block [{:keys [owners]} a b [i x j y :as block]]
  (let [places (similar a b block)
        before (reduce (fn [found [old new]] (update found new (fnil into #{}) (owners old))) {} places)
        ;; Without a comparison, the new lines can have what somebody else wrote.
        theirs? (if places #(contains? (before %) :other) (constantly (some #(contains? (owners %) :other) (range i x))))]
    {:owners (into {} (for [n (range j y)] [n (if (theirs? n) #{:me :other} #{:me})]))
     :places (or places {}) :lost #{}}))

(defn- tombstones
  "What is gone after one block, with the new line that it was before."
  [author a [i x j y] {:keys [owners places lost]}]
  (loop [old i, at j, found []]
    (if (= old x)
      found
      (let [place (places old)
            at (if (and place (<= at place y)) place at)
            who (if (= :me author)
                  #{:me}
                  (not-empty (cond-> (set (when place (owners place))) (or (lost old) (nil? place)) (conj :other))))]
        (recur (inc old) at (conj found {:at at :text (a old) :owners (or who #{:format})}))))))

(defn- step
  "The record after author, :me or :other, changed the text."
  [{:keys [owners gone] :as record} author text]
  (if (= text (:text record))
    record
    (let [a (lines (:text record)), b (lines text)
          pairs (compare-lines a b)
          changed (vec (blocks pairs (count a) (count b)))
          moves (if (= :me author) {} (moved a b changed))
          results (mapv #(if (= :me author) (my-block record a b %) (others-block record a b moves %)) changed)
          kept (into {} (map (fn [[i j]] [j (owners i)])) pairs)
          new-owners (reduce into kept (map :owners results))
          followed (into {} (map (fn [[i j]] [i j])) pairs)
          position (fn [at]
                     (or (followed at)
                         (some (fn [[[i x j y] {:keys [places]}]] (when (and (<= i at) (< at x)) (if (= at i) j (get places at y))))
                               (map vector changed results))
                         (count b)))
          old-gone (map #(update % :at position) gone)
          new-gone (mapcat #(tombstones author a %1 %2) changed results)]
      {:text text
       :owners (mapv #(get new-owners %) (range (count b)))
       :gone (vec (take-last 5000 (sort-by :at (concat old-gone new-gone))))})))

(defn wrote
  "The record after we replaced the text before with after. What before has that the
  record does not is the work of somebody else."
  [record before after]
  (-> record (step :other (or before "")) (step :me after)))

(defn observed
  "The record for the text that the file has now, against the text that is committed
  now. In this, :gone has only and all lines of the committed text that are not there."
  [record committed text]
  (let [{:keys [owners gone]} (step record :other text)
        a (lines (or committed "")), b (lines text)
        pairs (compare-lines a b)
        same (into #{} (map second) pairs)
        ;; Text can be in a new commit that somebody made elsewhere.
        owner (fn [n] (if (same n) #{} (or (not-empty (owners n)) #{:other})))]
    (loop [[[i x j y] & more] (blocks pairs (count a) (count b)), left gone, found []]
      (if-not i
        {:text text :owners (mapv owner (range (count b))) :gone found}
        (let [[left found]
              (loop [old i, at j, left left, found found]
                (if (= old x)
                  [left found]
                  (let [line (same-ends (a old))
                        candidate (first (sort-by #(abs (- (:at %) at)) (filter #(and (<= j (:at %) y) (= line (same-ends (:text %)))) left)))
                        at (max at (:at candidate at))]
                    (recur (inc old) at (if candidate (let [[before [_ & after]] (split-with #(not (identical? candidate %)) left)] (concat before after)) left)
                           (conj found {:at at :text (a old) :owners (:owners candidate #{:other})})))))]
          (recur more left found))))))

;; Parts of a change

(defn- verdict [owners]
  (cond (= #{:me} owners) :mine
        (contains? owners :me) :unsure
        (= #{:format} owners) :format
        :else :other))

(defn- with-verdicts
  "Tells whose each changed line is. Lines that are gone share the doubt about the
  line in their place: one without the other would lose or repeat text."
  [rows]
  (->> (reverse rows)
       (reductions (fn [below {:keys [sign owners] :as row}]
                     (cond (nil? sign) row
                           (and (= "-" sign) (= :unsure (:verdict below))) (assoc row :verdict :unsure)
                           :else (assoc row :verdict (verdict owners))))
                   nil)
       rest reverse))

(defn rows
  "The committed text and the text of an observed record as one sequence of lines.
  Each has :text and, if it is changed, :sign - or +, its :verdict, and :part, the
  number of its part: neighbours that belong together because of whose they are.
  A verdict is :mine, :other, :format for a new layout only, or :unsure."
  [{:keys [text owners gone]}]
  (let [before (group-by :at gone)
        b (lines text)
        removed (fn [n] (map #(assoc (select-keys % [:text :owners]) :sign "-") (before n)))
        all (concat (mapcat (fn [n line] (concat (removed n) [(cond-> {:text line} (seq (owners n)) (assoc :sign "+" :owners (owners n)))])) (range) b)
                    (removed (count b)))]
    (first (reduce (fn [[found part last-verdict] {:keys [verdict] :as row}]
                     (let [part (if (or (nil? verdict) (= verdict last-verdict)) part (inc part))]
                       [(conj found (cond-> (dissoc row :owners) verdict (assoc :part part))) part verdict]))
                   [[] -1 nil] (with-verdicts all)))))

(defn choose
  "The committed text with only the parts for which take? is true."
  [rows take?]
  (str/join (keep (fn [{:keys [text sign part]}]
                    (case sign
                      nil text
                      "+" (when (take? part) text)
                      "-" (when-not (take? part) text)))
                  rows)))
