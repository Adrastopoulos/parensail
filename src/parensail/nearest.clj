(ns parensail.nearest
  "Finds the name that a mistyped word stands for.")

(defn- distance
  "How many letters to add, remove or replace to make b from a."
  [a b]
  (peek (reduce (fn [row [i x]]
                  (reduce (fn [next [j y]] (conj next (min (inc (peek next)) (inc (row (inc j))) (+ (row j) (if (= x y) 0 1)))))
                          [(inc i)] (map-indexed vector b)))
                (vec (range (inc (count b)))) (map-indexed vector a))))

(defn nearest
  "The name that is most like word, or nil if none is near."
  [word names]
  ;; Of two names that are as near, the one that begins like the word.
  (let [alike (fn [name] (count (take-while true? (map = word name))))
        [miss _ best] (first (sort (map #(vector (distance word %) (- (alike %)) %) names)))]
    (when (and best (<= miss (max 2 (quot (count word) 3)))) best)))
