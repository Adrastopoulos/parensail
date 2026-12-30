(ns parensail.workspace.search
  "Read literal matches from Git grep without buffering whole lines."
  (:import [java.io BufferedInputStream ByteArrayOutputStream InputStream OutputStream]
           [java.nio ByteBuffer CharBuffer]
           [java.nio.charset CharacterCodingException StandardCharsets]))

(defn- invalid [] (throw (ex-info "Malformed Git grep record" {})))

(defn- field [^InputStream reader limit]
  ;; A UTF-16 unit takes at most three bytes in UTF-8.
  (let [data (ByteArrayOutputStream.)]
    (loop []
      (let [b (.read reader)]
        (when-not (zero? b)
          (when (or (neg? b) (>= (.size data) (* 3 limit))) (invalid))
          (.write data b)
          (recur))))
    (let [s (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap (.toByteArray data)))]
      (if (<= (.length s) limit) (str s) (invalid)))))

(defn- number-field [reader]
  (let [s (field reader 19)
        n (when (re-matches #"[0-9]+" s) (parse-long s))]
    (if (and n (pos? n)) n (invalid))))

(def ^:private excerpt-limit 200)

(def ^:private context-bytes
  ;; Leave room for a trailing CR and a split character outside the excerpt.
  (* 3 (+ excerpt-limit 2)))

(defn- excerpt [^String s hit width]
  (let [n (count s)
        padding (quot (max 0 (- excerpt-limit 2 width)) 2)
        start (if (<= n excerpt-limit) 0
                  (min (- n (dec excerpt-limit)) (max 0 (- hit padding))))
        start (if (Character/isLowSurrogate (.charAt s start)) (inc start) start)
        left? (pos? start)
        end (+ start (if left? (dec excerpt-limit) excerpt-limit))
        right? (> n end)
        end (if right? (dec end) n)
        end (if (Character/isHighSurrogate (.charAt s (dec end))) (dec end) end)]
    (str (when left? "…") (subs s start end) (when right? "…"))))

(defn- matching-line [^InputStream reader ^String query column]
  ;; Git counts bytes. Check the literal before replacing bad bytes in the context.
  (let [prefix (ByteArrayOutputStream.)
        suffix (ByteArrayOutputStream.)
        needle (.encode (.newEncoder StandardCharsets/UTF_8) (CharBuffer/wrap query))]
    (loop [remaining (dec (long column))]
      (when (pos? remaining)
        (let [b (.read reader)]
          (when (or (<= b 0) (= b 10)) (invalid))
          (when (<= remaining context-bytes) (.write prefix b))
          (recur (dec remaining)))))
    (while (.hasRemaining needle)
      (when-not (= (.read reader) (Byte/toUnsignedInt (.get needle))) (invalid)))
    (loop []
      (let [b (.read reader)]
        (when (<= b 0) (invalid))
        (when-not (= b 10)
          (when (< (.size suffix) context-bytes) (.write suffix b))
          (recur))))
    (let [before (.toString prefix StandardCharsets/UTF_8)
          after (.toString suffix StandardCharsets/UTF_8)
          after (if (.endsWith after "\r") (subs after 0 (dec (count after))) after)]
      (excerpt (str before query after) (count before) (count query)))))

(defn- match [reader query]
  (let [path (field reader 8192)
        line (number-field reader)
        column (number-field reader)]
    (when (empty? path) (invalid))
    {:path path :line line :column column :excerpt (matching-line reader query column)}))

(defn read-matches
  "Decode git grep -n --column -z -H for a nonempty single-line literal.
  Replace invalid UTF-8 only in excerpts. Stop on malformed output or after
  32 hits, draining but not closing input."
  [^InputStream input query]
  (let [reader (BufferedInputStream. input)]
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
      (finally (.transferTo reader (OutputStream/nullOutputStream))))))
