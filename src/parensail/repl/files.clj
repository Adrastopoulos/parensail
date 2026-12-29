(ns parensail.repl.files
  "Text changes inside the worker. Only bounded previews cross the process boundary."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.guidance.files :as files]
            [parensail.ui.mention :as mention]
            [parensail.repl.changes :as review])
  (:import [java.nio.file Files LinkOption OpenOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *changed!* nil)
(def ^:dynamic *wrote!*
  "Takes the absolute path of a file with its text before, or nil, and after a write."
  nil)
(def ^:dynamic *image!* "Sends the bytes of a stream to the host as an image." nil)
(def ^:private edits (review/tracker))

(defn changes
  "Review helper writes in this REPL only, not shell actions or current disk state."
  ([] (review/report edits))
  ([path] (review/report edits path)))
(def ^:private no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private ^Path workspace (.toPath (.getCanonicalFile (io/file "."))))
(def ^:private added
  "Other directories that the user allowed. The sandbox enforces them."
  (mapv #(.toPath (io/file %)) (remove str/blank? (str/split (System/getProperty "parensail.dirs" "") #":"))))

(def ^:private temporary
  "Where commands of this REPL put files that do not belong in the project."
  (.toPath (.getCanonicalFile (io/file (System/getProperty "java.io.tmpdir")))))

(defn- resolve-path [path outside]
  (when-not (or (and (string? path) (not (str/blank? path))) (instance? java.io.File path))
    (throw (ex-info "Use a relative workspace file path." {})))
  (let [p (.toPath (io/file path))
        real (.toPath (.getCanonicalFile (io/file path)))]
    (when (or (Files/isSymbolicLink p)
              (not (if (.isAbsolute p) (some #(.startsWith real ^Path %) outside) (.startsWith real workspace))))
      (throw (ex-info "Use a regular file with a path relative to this workspace, or absolute in an added directory." {})))
    real))

(defn- target [path & [outside]]
  (let [real (resolve-path path (or outside added))]
    (when (and (Files/exists real no-links) (not (Files/isRegularFile real no-links)))
      (throw (ex-info "Use a regular file." {})))
    real))

(defn- common [a b]
  (count (take-while true? (map = a b))))

(defn- prefix [^String s limit]
  (if (<= (count s) limit)
    s
    (subs s 0 (if (Character/isLowSurrogate (.charAt s limit)) (dec limit) limit))))

(defn- clip [s limit]
  (if (> (count s) limit) (str (prefix s limit) "…") s))

(defn- excerpt [lines limit]
  (mapv #(prefix % 512) (take limit lines)))

(defn- edit-lines [text]
  ;; Unlike split-lines, keep blank lines at the end, but not a phantom EOF line.
  (let [lines (str/split text #"\r?\n" -1)]
    (if (empty? (peek lines)) (pop lines) lines)))

(defn- breaks [^String s from to]
  (let [m (.region (re-matcher #"\n" s) from to)]
    (loop [n 0] (if (.find m) (recur (inc n)) n))))

(defn- line-start? [^String s i]
  (or (zero? i) (= \newline (.charAt s (dec i)))))

(defn- boundaries [original updated edits]
  ;; A shared line boundary in the unchanged gap lets us trim each side
  ;; independently. Otherwise both replacements affect the same line.
  (loop [[[start end replacement :as edit] & more] edits, prev 0, shift 0,
         old 0, new 0, cuts [[0 0]]]
    (if-not edit
      cuts
      (let [gap (breaks original prev start)
            a (+ old gap), b (+ new gap)
            separate? (or (pos? gap) (and (pos? prev) (line-start? original prev)
                                          (line-start? updated (+ prev shift))))]
        (recur more end (+ shift (- (count replacement) (- end start)))
               (+ a (breaks original start end)) (+ b (breaks replacement 0 (count replacement)))
               (cond-> cuts separate? (conj [a b])))))))

(defn- changed-ranges [a b cuts]
  (reduce (fn [ranges [[i j] [x y]]]
            (let [left (subvec a i x), right (subvec b j y)
                  head (common left right)
                  tail (min (- x i head) (- y j head) (common (rseq left) (rseq right)))
                  start (+ i head), end (- x tail), next-start (+ j head), next-end (- y tail)
                  [prev-i prev-x prev-j prev-y] (peek ranges)]
              (cond
                (and (= start end) (= next-start next-end)) ranges
                (and (= prev-x start) (= prev-y next-start))
                (conj (pop ranges) [prev-i end prev-j next-end])
                :else (conj ranges [start end next-start next-end]))))
          [] (partition 2 1 (conj cuts [(count a) (count b)]))))

(defn- edit-change [path original updated edits]
  (let [a (edit-lines original), b (edit-lines updated)
        ranges (changed-ranges a b (boundaries original updated edits))
        ;; Share the existing eight-line budget per side across visible hunks.
        visible (take 4 ranges)
        limit (quot 8 (max 1 (count visible)))
        hunks (mapv (fn [[i x j y]]
                      {:old-line (inc i) :line (inc j) :removed (- x i) :added (- y j)
                       :before (excerpt (subvec a i x) limit)
                       :after (excerpt (subvec b j y) limit)})
                    visible)]
    (if (empty? hunks)
      ;; The bytes changed but not the line content (for example a final LF).
      {:path path :line (max 1 (count a)) :before [] :after [] :added 0 :removed 0}
      (cond-> (assoc (dissoc (first hunks) :old-line) :path path)
        (next hunks)
        (assoc :hunks hunks
               :removed (reduce + (map (fn [[i x]] (- x i)) ranges))
               :added (reduce + (map (fn [[_ _ j y]] (- y j)) ranges)))))))

(defn- commit! [^Path file original ^String updated replacements]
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
        ;; Files with terminal control characters are still valid targets. Do
        ;; not let a review label failure invalidate an already committed edit.
        (when-not (re-find #"[\p{Cntrl}]" path)
          (review/record! edits path original updated))
        (when *wrote!* (*wrote!* (str file) original updated))
        (when *changed!*
          (*changed!* (edit-change path (or original "") updated (when (next replacements) replacements))))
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

(defn- excerpt! [^Path path byte-limit line-limit]
  ;; Reading the first N lines must not have to scan a gigabyte-long row.
  (let [{:keys [lines clipped?]} (files/text-prefix (.toFile (.getParent path)) [] (str (.getFileName path)) byte-limit line-limit)]
    (if-not lines
      (println "[not readable UTF-8 text]")
      (do
        (doseq [[i line] (map-indexed vector lines)]
          (println (str (inc i) ": " (clip line 512))))
        (when clipped? (println "[preview truncated]"))))))

(defn- children [^Path dir]
  (with-open [entries (Files/newDirectoryStream dir)]
    (->> (iterator-seq (.iterator entries))
         (remove #(str/starts-with? (str (.getFileName ^Path %)) "."))
         (take 65) (sort-by str))))

(defn- folder! [^Path dir overview?]
  (let [entries (children dir)
        small? (<= (count entries) 12)]
    (doseq [^Path path (take 64 entries)]
      (let [name (str (.getFileName path))]
        (cond (Files/isDirectory path no-links) (println (str name "/"))
              (Files/isRegularFile path no-links)
              (let [size (Files/size path)]
                (println name (str size "B"))
                (when (and small? (not (mention/private-name? name)))
                  (cond (<= size 4096) (excerpt! path 4096 100)
                        overview? (excerpt! path 1024 5))))
              :else (println name "[skipped]"))))
    (when (> (count entries) 64) (println "[more entries]"))
    ;; Only an explicit zero-argument request opts into a second level.
    ;; The same limits apply below it; never recursively walk a checkout.
    (when (and overview? small?)
      (let [folders (for [^Path child entries
                          :when (Files/isDirectory child no-links)
                          :let [name (str (.getFileName child))]
                          :when (not (or (mention/private-name? name) (#{"node_modules" "target" "dist" "build"} name)))]
                      child)]
        (doseq [^Path child (take 4 folders)]
          (println "---" (str (.getFileName child) "/"))
          (folder! child false))))))

(defn view
  "Print numbered previews. With no arguments, inspect the workspace and
  up to four immediate subfolders. A named folder covers just that level."
  ([] (folder! workspace true))
  ([first-path & more]
   (doseq [path (cons first-path more)]
     (println "---" (str path))
     (let [file (resolve-path path (conj added temporary))]
       (cond (Files/isDirectory file no-links) (folder! file false)
             (Files/isRegularFile file no-links) (excerpt! file 16384 100)
             :else (println "[not a regular file or directory]"))))))

(defn image
  "Attach a PNG, JPEG, GIF or WebP file of the workspace or $TMPDIR to the current tool result."
  [path]
  (let [file (target path (conj added temporary))]
    (when-not *image!* (throw (ex-info "Images cannot be attached here." {})))
    ;; The host ends a worker that sends more than this.
    (when (> (Files/size file) (* 32 1024 1024))
      (throw (ex-info "An image file can have up to 32 MiB." {})))
    (with-open [in (Files/newInputStream file (make-array OpenOption 0))]
      (*image!* in))))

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
                     0 edits)]
    (str (.append out text (int tail) (.length text)))))

(defn- prepare-edit [path pairs]
  (when-not (and (sequential? pairs) (seq pairs))
    (throw (ex-info "Supply one or more [old replacement] pairs." {})))
  (let [file (target path)
        text (Files/readString file)
        edits (sort-by first (map #(locate path text %) pairs))]
    [file text (replace-all text edits) edits]))

(defn- apply-edit! [[file original updated replacements]]
  (commit! file original updated replacements))

(defn edit
  "Replace unique, non-overlapping literals. A map of paths to pairs checks
  every file against its original before any write. Each file is then committed
  separately, with a fresh check for intervening changes."
  ([by-file]
   (when-not (and (map? by-file) (seq by-file))
     (throw (ex-info "Supply a map of paths to [old replacement] pairs." {})))
   (let [plans (mapv (fn [[path pairs]] (prepare-edit path pairs)) by-file)]
     (when-not (apply distinct? (map first plans))
       (throw (ex-info "Group replacements for the same file under one path." {})))
     (mapv apply-edit! plans)))
  ([path old replacement] (edit path [[old replacement]]))
  ([path pairs] (apply-edit! (prepare-edit path pairs))))

(defn- text-at [^Path file]
  (try (when (Files/isRegularFile file no-links) (Files/readString file)) (catch java.io.IOException _ nil)))

(defn watch-spit!
  "Lets spit in the forms of this process count as a write too."
  []
  (alter-var-root #'spit
                  (fn [spit]
                    (fn [target content & options]
                      (let [^Path file (when (and *wrote!* (or (string? target) (instance? java.io.File target)))
                                         (try (resolve-path target added) (catch Exception _ nil)))
                            new? (and file (Files/notExists file no-links))
                            before (when file (text-at file))]
                        (apply spit target content options)
                        (when-let [after (when (or new? before) (some-> file text-at))] (*wrote!* (str file) before after)))))))

(defn write
  "Replace or create a workspace text file."
  [path text]
  (when-not (string? text)
    (throw (ex-info "Supply file content as a string." {})))
  (let [file (target path)]
    (commit! file (when (Files/exists file no-links) (Files/readString file)) text nil)))
