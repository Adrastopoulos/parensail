(ns parensail.config.edit
  "Changes single entries in the text of a settings file. Comments, order and
  unknown entries stay as the person wrote them."
  (:refer-clojure :exclude [remove])
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import [java.io File PushbackReader StringReader]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- by-hand []
  (ex-info "The settings file has a form that Parensail cannot change. Change it by hand." {}))

(defn- read-form
  "The form that begins at start, and the index after it."
  [^String text start]
  (let [in (PushbackReader. (StringReader. (subs text start)))
        form (try (edn/read {:default tagged-literal} in)
                  (catch RuntimeException _ (throw (by-hand))))]
    [form (- (count text) (count (slurp in)))]))

(defn- skip
  "The index of the next form or closing delimiter."
  [^String text start]
  (loop [i start]
    (if (>= i (count text))
      i
      (let [c (.charAt text i)]
        (cond
          (or (Character/isWhitespace c) (= \, c)) (recur (inc i))
          (= \; c) (recur (long (or (str/index-of text "\n" i) (count text))))
          (.startsWith text "#_" i) (recur (long (second (read-form text (skip text (+ i 2))))))
          :else i)))))

(defn- map-at
  "Where the :entries of the map at start are, and its :close."
  [^String text start]
  (when-not (.startsWith text "{" start) (throw (by-hand)))
  (loop [i (skip text (inc start)) entries []]
    (if (.startsWith text "}" i)
      {:entries entries :close i}
      (let [[key end] (read-form text i)
            value (skip text end)
            [_ end] (read-form text value)]
        (recur (long (skip text end)) (conj entries {:key key :from i :value value :end end}))))))

(defn- line-start [^String text i]
  (inc (.lastIndexOf text "\n" (int (dec i)))))

(defn- insert [text {:keys [entries close]} entry]
  (let [start (line-start text close)
        column (when-let [{:keys [from]} (first entries)] (- from (line-start text from)))]
    (cond
      (nil? column) (str (subs text 0 close) entry (subs text close))
      ;; A line of its own has the closing delimiter, such as after a comment.
      (str/blank? (subs text start close)) (str (subs text 0 start) (.repeat " " column) entry "\n" (subs text start))
      :else (str (subs text 0 close) "\n" (.repeat " " column) entry (subs text close)))))

(defn- put-at [text start [key & more] value]
  (let [{:keys [entries] :as found} (map-at text start)
        entry (some #(when (= key (:key %)) %) entries)]
    (cond
      (and entry more) (put-at text (:value entry) more value)
      entry (str (subs text 0 (:value entry)) (pr-str value) (subs text (:end entry)))
      :else (insert text found (str (pr-str key) " " (pr-str (if more (assoc-in {} more value) value)))))))

(defn- remove-at [text start [key & more]]
  (when-let [{:keys [from value end]} (some #(when (= key (:key %)) %) (:entries (map-at text start)))]
    (if more
      (remove-at text value more)
      (let [line (line-start text from)
            first? (str/blank? (subs text line from))
            before (subs text 0 line)]
        (cond
          (and first? (.startsWith ^String text "\n" end)) (str before (subs text (inc end)))
          ;; The delimiter goes to the end of the line above, unless that has a comment.
          (and first? (pos? line) (.startsWith ^String text "}" end)
               (not (str/includes? (subs before (line-start before (dec line))) ";")))
          (str (str/trimr before) (subs text end))
          :else (str (subs text 0 from) (subs text end)))))))

(defn- checked [before after change]
  (when-not (= (change (first (read-form before 0))) (first (read-form after 0))) (throw (by-hand)))
  after)

(defn put
  "The text with value at a path of keys."
  [text path value]
  (checked text (put-at text (skip text 0) path value) #(assoc-in % path value)))

(defn remove
  "The text without the entry at a path of keys."
  [text path]
  (if-let [after (remove-at text (skip text 0) path)]
    (checked text after #(if (next path) (update-in % (butlast path) dissoc (last path)) (dissoc % (first path))))
    text))

;; Files

(defn- only-user []
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))]))

(defn- beside! ^Path [^Path path text]
  (let [part (Files/createTempFile (.getParent path) ".new-" "" (only-user))]
    (Files/writeString part text (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
    part))

(defn write-new!
  "Writes a file that only this user can read. Fails if there is one already."
  [^File file text]
  (let [path (.toPath (.getAbsoluteFile file))
        part (beside! path text)]
    ;; Unlike a move, a link never replaces a file.
    (try (Files/createLink path part)
         (catch java.nio.file.FileAlreadyExistsException _ (throw (ex-info (str file " exists already.") {})))
         (finally (Files/deleteIfExists part)))))

(defn write-private!
  "Writes a file that only this user can read, also in place of one."
  [^File file text]
  (let [path (.toPath (.getAbsoluteFile file))
        part (beside! path text)]
    (try (Files/move part path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
         (finally (Files/deleteIfExists part)))))

(defn update!
  "Replaces the text of a file with (change text), at once and with the same rights.
  A link to the file stays."
  [^File file change]
  (let [path (.toRealPath (.toPath file) (make-array LinkOption 0))
        before (Files/readString path)
        after (change before)]
    (when-not (= before after)
      (when-not (Files/isWritable path) (throw (ex-info (str file " is read-only.") {})))
      (let [part (beside! path after)]
        (try
          (Files/setPosixFilePermissions part (Files/getPosixFilePermissions path (make-array LinkOption 0)))
          (when-not (= before (Files/readString path))
            (throw (ex-info (str file " changed meanwhile. Try again.") {})))
          (Files/move part path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
          (finally (Files/deleteIfExists part)))))))
