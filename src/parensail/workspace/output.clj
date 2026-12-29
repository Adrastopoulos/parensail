(ns parensail.workspace.output
  "What one cell or command prints. A file without a name has all of it, so it
  goes away with the process. Positions are bytes of the UTF-8 text."
  (:import [java.io File RandomAccessFile]
           [java.nio.charset StandardCharsets]))

(def ^:private part-limit
  "A program that never stops printing must not fill the disk. Of longer output,
  the first and the last part of this size stay."
  (* 256 1024 1024))

(defn open
  "id is the name by which the agent can read pages."
  ([] (open nil))
  ([id] (open id part-limit))
  ([id limit] {:id id :limit limit :state (atom {:total 0})}))

(defn total [{:keys [state]}] (:total @state))

(defn- temporary-file
  "Not a channel, because an interrupt closes a channel for everyone."
  ^RandomAccessFile []
  (let [path (File/createTempFile "parensail-out" nil)
        file (RandomAccessFile. path "rw")]
    ;; The space is free again when nothing refers to the open file.
    (.delete path)
    file))

(defn- pieces
  "Where the n bytes from position p are: [place in the file, offset, length]."
  [limit p n]
  (loop [offset 0, found []]
    (if (= offset n)
      found
      (let [p (+ p offset)
            place (if (< p limit) p (+ limit (rem p limit)))
            length (min (- n offset) (- limit (rem p limit)))]
        (recur (+ offset length) (conj found [place offset length]))))))

(defn append! [{:keys [state limit]} ^bytes data offset length]
  (when (pos? length)
    (locking state
      (let [{:keys [total file]} @state
            ^RandomAccessFile file (or file (temporary-file))]
        (doseq [[place from n] (pieces limit total length)]
          (.seek file place)
          (.write file data (int (+ offset from)) (int n)))
        (swap! state assoc :file file :total (+ total length)))))
  nil)

(defn append-text! [output ^String text]
  (let [data (.getBytes text StandardCharsets/UTF_8)]
    (append! output data 0 (alength data))))

(defn- slice ^bytes [{:keys [state limit]} from to]
  (let [data (byte-array (- to from))]
    (when-let [^RandomAccessFile file (:file @state)]
      (doseq [[place offset n] (pieces limit from (- to from))]
        (.seek file place)
        (.readFully file data (int offset) (int n))))
    data))

(defn- continuation? [^bytes data i] (= 0x80 (bit-and 0xC0 (aget data i))))

(defn- whole
  "The first and last position of data without a character that is cut in two."
  [^bytes data at-start? at-end?]
  (let [n (alength data)
        start (if at-start? 0 (count (take-while #(continuation? data %) (range (min 3 n)))))
        lead (when-not at-end? (first (remove #(continuation? data %) (range (dec n) (max -1 (- n 5)) -1))))
        needs (when lead (let [b (bit-and 0xFF (aget data lead))] (cond (>= b 0xF0) 4 (>= b 0xE0) 3 (>= b 0xC0) 2 :else 1)))]
    [start (max start (if (and lead (> (+ lead needs) n)) lead n))]))

(defn- text [data [from to]] (String. ^bytes data (int from) (int (- to from)) StandardCharsets/UTF_8))

(defn page
  "At most size bytes from a position, as :out, with :next when there is more."
  [{:keys [state limit] :as output} from size]
  (locking state
    (let [{:keys [total]} @state
          ;; The middle of an extreme output is gone.
          from (if (and (nat-int? from) (<= limit from (- total limit))) (- total limit) from)]
      (when-not (and (nat-int? from) (<= from total))
        (throw (ex-info (str "Give an offset within the output, from 0 to " total ".") {:argument true})))
      (let [to (min total (+ from size) (if (and (< from limit) (> total (* 2 limit))) limit total))
            data (slice output from to)
            [_ end :as part] (whole data (zero? from) (= to total))]
        (cond-> {:out (text data part)}
          (< (+ from end) total) (assoc :next (+ from end)))))))

(defn ending
  "The last bytes, at most size."
  [{:keys [state] :as output} size]
  (locking state
    (let [{:keys [total]} @state
          data (slice output (max 0 (- total size)) total)]
      (text data (whole data (<= total size) true)))))

(defn cut?
  "Whether output is too long for a reader who wants about size bytes. A little more
  costs less than a notice about the rest and another request for it."
  [output size]
  (> (total output) (+ size (quot size 2))))

(defn excerpt
  "All of a short output. Of a longer one the start and more of the end, where
  the cause of a failure is."
  [{:keys [state id] :as output} size]
  (locking state
    (if-not (cut? output size)
      (:out (page output 0 (total output)))
      (let [{:keys [out next]} (page output 0 (quot size 4))
            end (ending output (- size (quot size 4)))]
        (str out "\n[… " (- (total output) size) " bytes omitted"
             (when id (str ". (job/result " (pr-str id) " " next ") continues here")) "]\n" end)))))
