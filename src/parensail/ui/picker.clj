(ns parensail.ui.picker
  "A list to choose from and a question to answer, as values: keys go in, rows come
  out. The menu of the editor uses the same rows."
  (:require [clojure.string :as str]
            [parensail.ui.markdown :as markdown]
            [parensail.ui.theme :as theme])
  (:import [org.jline.utils AttributedString]))

(defn option-row
  "One option, with its description in muted text from column on."
  ^AttributedString [theme width column marked? text description]
  (let [value (theme/clip text width)
        gap (max 2 (- (+ 2 column) (theme/columns value)))
        room (- width (theme/columns value) gap)
        description (when (and (seq description) (>= room 6)) (theme/clip (str/replace description #"[\p{C}\t]" " ") room))]
    (theme/line theme [(if marked? "❯ " "  ") :accent] [value (when marked? :strong)]
                [(when description (.repeat " " (int gap)))] [description :muted])))

(defn window
  "The range of n options to show, at most limit, with the marked one inside."
  [index n limit]
  (let [start (max 0 (min (- index (min 2 (dec limit))) (- n limit)))]
    (range start (min n (+ start limit)))))

(defn column
  "Where the descriptions of these texts begin."
  [texts]
  (min 40 (transduce (map theme/columns) max 0 texts)))

;; A list has :title, :notes, a :problem and :items, each with a :label, a :detail and
;; a :value. A question has :secret? and no :items. :busy is a text to wait with.

(defn options
  "The items that the typed words name."
  [{:keys [items text]}]
  (let [words (remove str/blank? (str/split (str/lower-case (str text)) #"\s+"))]
    (filterv (fn [{:keys [label detail]}]
               (let [all (str/lower-case (str label " " detail))] (every? #(str/includes? all %) words)))
             items)))

(def ^:private keys-of-text
  #"(?s)\u001b\[200~|\u001b\[201~|\u001b\[[0-9;?]*[@-~]|\u001bO.|\u001b[^\[\]O]|.")

(def ^:private names
  {"\u001b[A" :up "\u001bOA" :up "\u0010" :up "\u001b[B" :down "\u001bOB" :down "\u000e" :down
   "\u001b[5~" :page-up "\u001b[6~" :page-down "\r" :enter "\n" :enter "\u001b" :escape
   "\u0003" :stop "\u0004" :end "\u007f" :delete "\b" :delete "\u0015" :clear
   "\u001b[200~" :paste "\u001b[201~" :pasted})

(defn- shorter [^String text]
  (if (seq text) (subs text 0 (.offsetByCodePoints text (count text) -1)) text))

(defn- press [{:keys [items text index paste? busy] :as form} token]
  (let [key (names token)
        typed? (not (re-find #"\p{Cc}" token))
        found (when items (options form))
        move #(assoc form :index (if (seq found) (% (or index 0) (count found)) 0))]
    (cond
      busy (case key :escape (assoc form :outcome :back) :stop (assoc form :outcome :stop) form)
      (and paste? (not= :pasted key)) (cond-> form typed? (assoc :text (str text token) :index 0))
      typed? (assoc form :text (str text token) :index 0)
      :else
      (case key
        :paste (assoc form :paste? true)
        :pasted (assoc form :paste? false)
        :up (move #(mod (dec %1) %2))
        :down (move #(mod (inc %1) %2))
        :page-up (move (fn [i _] (max 0 (- i 8))))
        :page-down (move #(min (dec %2) (+ %1 8)))
        :delete (assoc form :text (shorter text) :index 0)
        :clear (assoc form :text "" :index 0)
        :enter (cond (nil? items) (assoc form :outcome {:value (str/trim (str text))})
                     (seq found) (assoc form :outcome {:value (:value (nth found (or index 0)))})
                     :else form)
        :escape (assoc form :outcome :back)
        :stop (assoc form :outcome :stop)
        :end (cond-> form (str/blank? text) (assoc :outcome :stop))
        form))))

(defn type-text
  "The form after the keys in text. An answer is its :outcome: {:value v}, :back or :stop."
  [form text]
  (reduce (fn [form token] (let [form (press form token)] (if (:outcome form) (reduced form) form)))
          form (re-seq keys-of-text text)))

(defn- tail
  "The end of text that fits, so that the place to type stays visible."
  [text width]
  (loop [text text]
    (if (<= (theme/columns text) width) text (recur (subs text (.offsetByCodePoints ^String text 0 1))))))

(defn- wrapped [text width]
  (when text (markdown/literal-lines text width)))

(defn- hint [{:keys [items busy first? hint] :as form} shown]
  (let [n (count (options form))]
    (str/join " · " (remove nil? [(when (and items (< (count shown) n)) (str (inc (:index form 0)) "/" n))
                                  hint
                                  (when-not busy "Enter")
                                  (if first? "Esc ends" "Esc goes back")
                                  (when items "↑↓ choose") (when items "type to filter")]))))

(defn rows
  "The :rows of a form and its :cursor, a column and a row of these."
  [{:keys [title notes problem items text secret? busy index] :as form} theme {:keys [cols height]}]
  (let [width (max 8 (- cols 3))
        indent (fn [key] #(theme/line theme ["  "] [% key]))
        found (when items (options form))
        typed (cond busy nil
                    items (when (seq text) (tail text (- width 2)))
                    :else (tail (if secret? (.repeat "•" (int (.codePointCount ^String (str text) 0 (count text)))) (str text)) (- width 2)))
        input (when typed (theme/line theme [(if items "/ " "❯ ") :accent] [typed]))
        ;; The title, what is typed and one line of help are there in any case. Then
        ;; some options come before the notes.
        free (- height (if input 1 0) 1)
        parts [(map (indent :strong) (wrapped title width))
               (map (indent :bad) (wrapped problem width))
               (map (indent :muted) (wrapped notes width))]
        wanted (min 3 (count found))
        above (reduce (fn [above part] (if (<= (+ (count above) (count part) wanted) free) (into above part) above)) [] parts)
        room (max 1 (min 10 (- free (count above))))
        shown (when (seq found) (window (or index 0) (count found) room))
        column (column (map #(:label (nth found %)) shown))
        list (cond busy [((indent :muted) busy)]
                   shown (mapv #(let [{:keys [label detail]} (nth found %)]
                                  (option-row theme (dec width) column (= % (or index 0)) label detail)) shown)
                   items [((indent :muted) "Nothing here has these words.")])
        all (-> above (into (when input [input])) (into list)
                (conj (theme/line theme ["  "] [(theme/clip (hint form shown) width) :dim])))]
    {:rows all
     :cursor (cond input [(theme/columns input) (count above)]
                   shown [0 (+ (count above) (- (or index 0) (first shown)))]
                   :else [0 (dec (count all))])}))
