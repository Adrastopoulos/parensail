(ns parensail.agent.guidance.files
  "Reads guidance files. The worker can rename any workspace subdirectory between
  a check and an open. So descend relative to open descriptors, and never
  re-resolve a checked path."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File IOException]
           [java.nio.channels Channels]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files InvalidPathException LinkOption SecureDirectoryStream]
           [java.nio.file.attribute BasicFileAttributeView FileAttribute]
           [org.snakeyaml.engine.v2.api Load LoadSettings]
           [org.snakeyaml.engine.v2.schema FailsafeSchema]))

(def file-limit 65536)

(def ^:private no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn visit
  "Calls f with the open directory at dirs below root. Returns nil when a part is missing or a link."
  [root dirs f]
  (letfn [(step [^SecureDirectoryStream dir [part & more]]
            (if part
              (with-open [child (.newDirectoryStream dir (.toPath (io/file part)) no-links)]
                (step child more))
              (f dir)))]
    (try
      (with-open [dir (Files/newDirectoryStream (.toPath (io/file root)))]
        (when-not (instance? SecureDirectoryStream dir)
          (throw (ex-info "Guidance needs a Java runtime with secure directory access." {})))
        (step dir dirs))
      (catch IOException _ nil)
      (catch InvalidPathException _ nil))))

(defn- read-regular [root dirs filename read!]
  (visit root dirs
         (fn [^SecureDirectoryStream dir]
           (let [path (.toPath (io/file filename))
                 view (.getFileAttributeView dir path BasicFileAttributeView no-links)]
             (if-not (.isRegularFile (.readAttributes ^BasicFileAttributeView view))
               {:skipped "not a regular file"}
               (with-open [in (Channels/newInputStream
                               (.newByteChannel dir path #{LinkOption/NOFOLLOW_LINKS}
                                                (make-array FileAttribute 0)))]
                 (read! in)))))))

(defn read-file
  "Returns {:text s}, {:skipped reason}, or nil when the file is missing or unreadable."
  [root dirs filename]
  (read-regular root dirs filename
                (fn [^java.io.InputStream in]
                  (let [bytes (.readNBytes in (inc file-limit))]
                    (if (> (alength bytes) file-limit)
                      {:skipped "over 64 KiB"}
                      {:text (String. bytes StandardCharsets/UTF_8)})))))

(defn- link-target
  "Where a link to a Markdown file leads, as the directories and the name below root.
  Nil for any other file, and for a target outside root."
  [root dirs filename]
  (try
    (let [root (.normalize (.toAbsolutePath (.toPath (io/file root))))
          link (.toPath ^File (apply io/file (str root) (concat dirs [filename])))
          target (.normalize (.resolveSibling link (Files/readSymbolicLink link)))]
      (when (and (.startsWith target root) (str/ends-with? (str target) ".md"))
        (let [parts (mapv str (.relativize root target))]
          [(pop parts) (peek parts)])))
    (catch IOException _ nil)
    (catch InvalidPathException _ nil)))

(defn read-linked
  "Like read-file, but a link to a Markdown file below root gives the text of its target.
  The worker can change the link meanwhile. So the target only names a new descent
  from root, which follows no links and cannot leave root."
  [root dirs filename]
  (or (when-let [[dirs filename] (link-target root dirs filename)]
        (read-file root dirs filename))
      (read-file root dirs filename)))

(defn text-prefix
  "A bounded UTF-8 preview. Reject malformed files and NULs; a multibyte
  character cut at the byte limit belongs to the part we do not show."
  [root dirs filename limit line-limit]
  (read-regular root dirs filename
                (fn [^java.io.InputStream in]
                  (let [bytes (.readNBytes in (inc limit))
                        clipped? (> (alength bytes) limit)
                        data (java.nio.ByteBuffer/wrap bytes 0 (min limit (alength bytes)))
                        out (java.nio.CharBuffer/allocate (.remaining data))
                        result (.decode (.newDecoder StandardCharsets/UTF_8) data out (not clipped?))]
                    (when-not (.isError result)
                      (let [text (str (.flip out))]
                        (when-not (.contains text "\u0000")
                          ;; String.lines handles CR, LF and CRLF without a phantom
                          ;; line at EOF. Take one extra line to detect truncation.
                          (let [lines (.toList (.limit (.lines text) (inc line-limit)))]
                            {:lines (if (> (count lines) line-limit) (.subList lines 0 line-limit) lines)
                             :clipped? (or clipped? (> (count lines) line-limit))}))))))))

(defn directory-key [^SecureDirectoryStream dir]
  (let [view (.getFileAttributeView dir BasicFileAttributeView)]
    (.fileKey (.readAttributes ^BasicFileAttributeView view))))

(def ^:private yaml
  (-> (LoadSettings/builder)
      (.setSchema (FailsafeSchema.))
      (.setAllowDuplicateKeys false)
      (.setAllowNonScalarKeys false)
      (.setMaxAliasesForCollections 0)
      (.setCodePointLimit 8192)
      .build))

(defn front-matter
  "The YAML header of a Markdown text as a map of strings, lists and maps, and the
  text below it. The map is nil without a header that can be read."
  [source]
  (if-let [[whole header] (and source (re-find #"(?s)\A---\r?\n(.{1,8192}?)\r?\n---(?:\r?\n|$)" source))]
    [(try (let [data (.loadFromString (Load. yaml) header)] (when (instance? java.util.Map data) (into {} data)))
          (catch Exception _ nil)
          ;; The composer recurses once per nested collection, and has no depth limit.
          (catch StackOverflowError _ nil))
     (subs source (count whole))]
    [nil source]))

(defn one-line
  "Text for a list. Escapes and invisible characters must not reach the terminal or the model."
  [text]
  (when (string? text)
    (not-empty (.trim ^String (.replaceAll ^String text "[\\s\\p{Z}\\p{Cc}\\p{Cf}]+" " ")))))
