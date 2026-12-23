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
  (let [p (.toPath (io/file path))
        real (.toPath (.getCanonicalFile (io/file path)))]
    (when (or (.isAbsolute p) (Files/isSymbolicLink p) (not (.startsWith real workspace)))
      (throw (ex-info "Use a regular file inside this workspace." {})))
    real))

(defn- lines [text]
  (if (empty? text) [] (str/split-lines text)))

(defn- common [a b]
  (count (take-while true? (map = a b))))

(defn- excerpt [lines]
  (mapv #(subs % 0 (min (count %) 512)) (take 8 lines)))

(defn- change [path original updated]
  (let [a (lines original)
        b (lines updated)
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

(defn edit
  "Replace one unique literal occurrence in a workspace text file."
  [path ^String old replacement]
  (let [file (target path)
        text (Files/readString file)
        start (.indexOf text old)]
    (when (or (empty? old) (neg? start) (not= start (.lastIndexOf text old)))
      (throw (ex-info (str "Expected one exact match in " path ", found "
                           (if (neg? start) "none." "more than one.")) {})))
    (commit! file text (str (subs text 0 start) replacement (subs text (+ start (count old)))))))

(defn write
  "Replace or create a workspace text file."
  [path text]
  (let [file (target path)]
    (commit! file (when (Files/exists file no-links) (Files/readString file)) text)))
