(ns parensail.workspace.search
  (:import [java.io BufferedReader InputStream InputStreamReader OutputStream]
           [java.nio.charset CharacterCodingException StandardCharsets]))

(defn- invalid [] (throw (ex-info "Malformed Git grep record" {})))

(defn- field [^BufferedReader reader limit]
  (let [s (StringBuilder.)]
    (loop []
      (let [c (.read reader)]
        (cond
          (zero? c) (str s)
          (or (neg? c) (>= (.length s) limit)) (invalid)
          :else (do (.append s (char c)) (recur)))))))

(defn- number-field [reader]
  (let [s (field reader 19)
        n (when (re-matches #"[0-9]+" s) (parse-long s))]
    (if (and n (pos? n)) n (invalid))))

(defn- excerpt [^String s hit width left? right?]
  (let [n (count s)
        start (if (<= n 200) 0
                  (min (- n 199) (max 0 (- hit (quot (max 0 (- 198 width)) 2)))))
        start (if (Character/isLowSurrogate (.charAt s start)) (inc start) start)
        left? (or left? (pos? start))
        end (+ start (if left? 199 200))
        right? (or right? (> n end))
        end (min n (if right? (dec end) end))
        end (if (Character/isHighSurrogate (.charAt s (dec end))) (dec end) end)]
    (str (when left? "…") (subs s start end) (when right? "…"))))

(defn- matching-line [^BufferedReader reader ^String query column]
  ;; Count UTF-8 bytes up to the hit. Keep at most 600 preceding bytes and
  ;; 202 following UTF-16 units, checking the delimiter even on long lines.
  (let [s (StringBuilder.)
        offset (dec (long column))]
    (loop [remaining offset]
      (when (pos? remaining)
        (let [c (.read reader)]
          (when (or (<= c 0) (= c 10)) (invalid))
          (when (and (<= remaining 600)
                     (not (and (zero? (.length s)) (Character/isLowSurrogate (char c)))))
            (.append s (char c)))
          ;; Each half of a surrogate pair accounts for two of its four bytes.
          (let [size (long (cond (< c 128) 1
                                 (or (< c 2048) (Character/isSurrogate (char c))) 2
                                 :else 3))]
            (when (> size remaining) (invalid))
            (recur (- remaining size))))))
    (let [hit (.length s)]
      (loop [i 0]
        (let [c (.read reader)]
          (cond
            (<= c 0) (invalid)
            (= c 10) (do
                       (when (< i (.length query)) (invalid))
                       (when (and (<= i 202) (= \return (.charAt s (dec (.length s)))))
                         (.setLength s (dec (.length s))))
                       (excerpt (str s) hit (.length query) (> offset 600) (> i 202)))
            :else (do
                    (when (and (< i (.length query)) (not= c (int (.charAt query i)))) (invalid))
                    (when (< i 202) (.append s (char c)))
                    (recur (inc i)))))))))

(defn- match [reader query]
  (let [path (field reader 8192)
        line (number-field reader)
        column (number-field reader)]
    (when (empty? path) (invalid))
    {:path path :line line :column column :excerpt (matching-line reader query column)}))

(defn read-matches
  "Decode git grep -n --column -z -H for a nonempty single-line literal.
  Stop on malformed output or after 32 hits, draining but not closing input."
  [^InputStream input query]
  (let [reader (BufferedReader. (InputStreamReader. input (.newDecoder StandardCharsets/UTF_8)))]
    (try
      (loop [hits []]
        (let [row (try
                    (.mark reader 1)
                    (cond
                      (= -1 (.read reader)) :done
                      (= 32 (count hits)) :cut
                      :else (do (.reset reader) (match reader query)))
                    (catch CharacterCodingException _ :cut)
                    (catch clojure.lang.ExceptionInfo _ :cut))]
          (if (map? row)
            (recur (conj hits row))
            {:matches hits :truncated? (= row :cut)})))
      (finally (.transferTo input (OutputStream/nullOutputStream))))))
