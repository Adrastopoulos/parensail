(ns parensail.repl.files
  "Text changes inside the worker. Only bounded previews cross the process boundary."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio.file Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *changed!* nil)
(def ^:private no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private ^Path workspace (.toPath (.getCanonicalFile (io/file "."))))

(defn- target [path]
  (when-not (or (and (string? path) (not (str/blank? path))) (instance? java.io.File path))
    (throw (ex-info "Use a relative workspace file path." {})))
  (let [p (.toPath (io/file path))
        real (.toPath (.getCanonicalFile (io/file path)))]
    (when (or (.isAbsolute p) (Files/isSymbolicLink p) (not (.startsWith real workspace))
              (and (Files/exists real no-links) (not (Files/isRegularFile real no-links))))
      (throw (ex-info "Use a regular file inside this workspace." {})))
    real))

(defn- preview-lines [text]
  (if (empty? text) [] (str/split-lines text)))

(defn- common [a b]
  (count (take-while true? (map = a b))))

(defn- prefix [^String s limit]
  (if (<= (count s) limit)
    s
    (subs s 0 (if (Character/isLowSurrogate (.charAt s limit)) (dec limit) limit))))

(defn- clip [s limit]
  (if (> (count s) limit) (str (prefix s limit) "…") s))

(defn- excerpt [lines]
  (mapv #(prefix % 512) (take 8 lines)))

(defn- change [path original updated]
  (let [a (preview-lines original)
        b (preview-lines updated)
        start (common a b)
        tail (min (- (count a) start) (- (count b) start) (common (rseq a) (rseq b)))
        before (subvec a start (- (count a) tail))
        after (subvec b start (- (count b) tail))]
    {:path path :line (inc start) :before (excerpt before) :after (excerpt after)
     :removed (count before) :added (count after)}))

(defn- commit! [^Path file original ^String updated]
  (let [path (str (.relativize workspace file))]
    (if (= original updated)
      {:path path :changed false}
      (let [parent (.getParent file)
            mode (when original (Files/getPosixFilePermissions file no-links))
            attrs (make-array FileAttribute 0)]
        (Files/createDirectories parent attrs)
        (let [tmp (Files/createTempFile parent ".parensail-" ".tmp" attrs)]
          (try
            (Files/writeString tmp updated (make-array OpenOption 0))
            (when mode (Files/setPosixFilePermissions tmp mode))
            (when (if original (not= original (Files/readString file)) (Files/exists file no-links))
              (throw (ex-info (str path " changed while editing. Read it again.") {})))
            (Files/move tmp file (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE]))
            (finally (Files/deleteIfExists tmp))))
        (when *changed!* (*changed!* (change path (or original "") updated)))
        {:path path :changed true}))))

;; Unlike readLine, retain only a bounded prefix even for a giant single line.
(defn- read-line! [^java.io.BufferedReader in keep?]
  (let [s (when keep? (StringBuilder.))]
    (loop [c (.read in), seen? false]
      (case c
        -1 (when seen? (str s))
        10 (str s)
        13 (do (.mark in 1)
               (when-not (= 10 (.read in)) (.reset in))
               (str s))
        (do (when (and s (<= (.length s) 512)) (.append s (char c)))
            (recur (.read in) true))))))

(defn lines
  "Read an inclusive 1-based UTF-8 window, up to 100 lines and 512 units per
  line. Stop at EOF. A start past EOF is an error."
  [path start end]
  (when-not (and (integer? start) (integer? end) (<= 1 start end) (< (- end start) 100))
    (throw (ex-info "Use positive line numbers, first <= last, at most 100 lines." {})))
  (with-open [in (Files/newBufferedReader (target path))]
    (loop [n 1, rows []]
      (if-let [line (when (<= n end) (read-line! in (>= n start)))]
        (recur (inc n) (cond-> rows (>= n start) (conj (str n ": " (clip line 512)))))
        (if (seq rows)
          (str/join "\n" rows)
          (throw (ex-info "First line is past the end of the file." {})))))))

(defn- positions [^String text ^String needle]
  ;; Advance by one, not by match length: overlapping hits count too.
  (loop [from 0, hits []]
    (let [i (.indexOf text needle (int from))]
      (if (or (neg? i) (= 5 (count hits)))
        hits
        (recur (inc i) (conj hits i))))))

(defn- location [^String text offset]
  (loop [i 0, line 1, col 1]
    (if (= i offset)
      (str line ":" col)
      (case (.charAt text i)
        \return (recur (inc i) (inc line) 1)
        \newline (recur (inc i) (if (and (pos? i) (= \return (.charAt text (dec i)))) line (inc line)) 1)
        (recur (inc i) line (inc col))))))

(defn- hint [^String text old]
  (when (str/includes? old "\n")
    (some (fn [anchor]
            (let [i (.indexOf text ^String anchor)]
              (when-not (neg? i)
                (str " Anchor " (pr-str (clip anchor 72)) " at " (location text i) "."))))
          (take 12 (sort-by count > (remove str/blank? (map str/trim (str/split-lines old))))))))

(defn- locate [path text pair]
  (when-not (and (sequential? pair) (= 2 (bounded-count 3 pair))
                 (every? string? pair) (seq (first pair)))
    (throw (ex-info "Use [old replacement] strings with non-empty old text." {})))
  (let [[old replacement] pair
        [start & more :as hits] (positions text old)]
    (when (or (nil? start) more)
      (throw (ex-info (str "Expected one exact match in " path ", found "
                           (if more
                             (str "more than one. First matches (line:column): "
                                  (str/join ", " (map #(location text %) hits)))
                             (str "none." (hint text old)))
                           " Use file/lines to inspect.") {})))
    [start (+ start (count old)) replacement]))

(defn- replace-all [^String text edits]
  (let [out (StringBuilder.)
        tail (reduce (fn [from [start end ^String replacement]]
                       (when (< start from)
                         (throw (ex-info (str "Overlapping edits at " (location text start) ".") {})))
                       (.append out text (int from) (int start))
                       (.append out replacement)
                       end)
                     0 (sort-by first edits))]
    (str (.append out text (int tail) (.length text)))))

(defn edit
  "Replace unique non-overlapping literals against one original workspace file."
  ([path old replacement] (edit path [[old replacement]]))
  ([path pairs]
   (when-not (and (sequential? pairs) (seq pairs))
     (throw (ex-info "Supply one or more [old replacement] pairs." {})))
   (let [file (target path)
         text (Files/readString file)
         edits (mapv #(locate path text %) pairs)]
     (commit! file text (replace-all text edits)))))

(defn write
  "Replace or create a workspace text file."
  [path text]
  (when-not (string? text)
    (throw (ex-info "Supply file content as a string." {})))
  (let [file (target path)]
    (commit! file (when (Files/exists file no-links) (Files/readString file)) text)))
