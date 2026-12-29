(ns parensail.ui.links
  "Files that the text on screen names, for a click of the person. The core finds
  them in the rows that it draws, so what opens is always what the row says."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform :as platform])
  (:import [java.io File]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(def ^:private keep-nanos "How long a look at the disk counts. Rows are drawn many times a second." 3000000000)

(defn- below? [^File file dirs]
  (some #(.startsWith (.toPath file) (.toPath (io/file %))) dirs))

(defn finder
  "Returns a function that gives the file for a text such as src/a.clj:12, or nil.
  dirs returns the directories of the chat. The first one is where a relative
  path starts. Nothing outside them and the person's home is looked at, because
  even a look can make a system mount a share."
  [dirs]
  (let [known (atom {})
        home (System/getProperty "user.home")
        look (fn [text]
               (let [dirs (dirs)
                     path (-> text (str/replace #":\d+(?:[:-]\d+)?$" "") (str/replace #"^~(?=/)" (str/re-quote-replacement home)))
                     within? #(when (and (below? % (cons home dirs)) (.isFile ^File %)) %)
                     file (.toFile (.normalize (.toPath (if (str/starts-with? path "/") (io/file path) (io/file (str (first dirs)) path)))))]
                 ;; A link can lead elsewhere, and its name can hide what it is.
                 (some-> (within? file) .getCanonicalFile within?)))]
    (fn [text]
      (when (and (< 2 (count text) 1000) (re-find #"[./]" text) (not (re-find #"\p{Cntrl}|://" text)))
        (let [now (System/nanoTime)
              [until file :as hit] (@known text)]
          (if (and hit (< now until))
            file
            (let [file (try (look text) (catch java.nio.file.InvalidPathException _ nil))]
              (swap! known #(assoc (if (< (count %) 2000) % {}) text [(+ now keep-nanos) file]))
              file)))))))

(defn- runs
  "The parts of a row in one style, such as code, without the spaces around them."
  [^AttributedString row]
  (loop [start 0 out []]
    (if (= start (.length row))
      out
      (let [end (.runLimit row start)
            text (subs (str row) start end)
            left (+ start (- (count text) (count (str/triml text))))]
        (recur end (cond-> out
                     (not (str/blank? text)) (conj {:from left :to (+ left (count (str/trim text))) :text (str/trim text)
                                                    :style (.styleAt row left)})))))))

(defn- words [{:keys [from text]}]
  (let [found (re-matcher #"[^\s\"'`()\[\]{}<>,;│┃]*[^\s\"'`()\[\]{}<>,;│┃.:]" text)]
    (loop [out []]
      (if (.find found)
        (recur (conj out {:from (+ from (.start found)) :to (+ from (.end found)) :text (.group found)}))
        out))))

(defn- broken
  "A name that starts at the end of one row and goes on in the next one."
  [find-file [above below]]
  (let [a (peek above) b (first below)]
    (when (and a b (= (:style a) (:style b)) (not= AttributedStyle/DEFAULT (:style a)))
      (some find-file [(str (:text a) (:text b)) (str (:text a) " " (:text b))]))))

(defn find-all
  "For each row, the links in it: :from and :to in characters, and the :file."
  [find-file rows]
  (let [parts (mapv runs rows)
        over (mapv (partial broken find-file) (partition 2 1 [[]] parts))]
    (vec (for [i (range (count rows))
               :let [parts (parts i)
                     above (when (pos? i) (over (dec i)))]]
           (vec (for [[k part] (map-indexed vector parts)
                      link (let [file (or (when (and above (zero? k)) above)
                                          (when (and (over i) (= k (dec (count parts)))) (over i))
                                          (find-file (:text part)))]
                             (if file
                               [(assoc part :file file)]
                               (keep #(when-let [file (find-file (:text %))] (assoc % :file file)) (words part))))]
                  (select-keys link [:from :to :file])))))))

(defn mark
  "The row with its links underlined."
  ^AttributedString [^AttributedString row links]
  (if (empty? links)
    row
    (let [out (AttributedStringBuilder.)
          linked? (fn [i] (some #(and (<= (:from %) i) (< i (:to %))) links))]
      (dotimes [i (.length row)]
        (let [^AttributedStyle style (.styleAt row i)]
          (.append out (str (.charAt row i)) (if (linked? i) (.underline style) style))))
      (.toAttributedString out))))

(defn at
  "The file of the link in a column of a row, both counted from 0."
  [^AttributedString row links column]
  (some (fn [{:keys [from to file]}]
          (when (and (<= (.columnLength (.subSequence row 0 from)) column)
                     (< column (.columnLength (.subSequence row 0 to))))
            file))
        links))

(defn- kind [^File file]
  (cond
    (re-find #"(?i)\.(?:png|jpe?g|gif|webp|heic|bmp|tiff?|pdf|mp3|wav|m4a|flac|ogg|mp4|mov|webm|mkv)$" (.getName file)) :media
    (with-open [in (io/input-stream file)] (not-any? zero? (.readNBytes in 8000))) :text
    :else :other))

(defn command
  "The command that shows a file. It never runs one: a text opens as text, and what
  no viewer is for is shown in its folder."
  [file]
  (platform/open-file (kind file) (str file)))
