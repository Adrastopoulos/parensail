(ns parensail.repl.changes
  "Worker-local snapshots of successful helper writes, not workspace state."
  (:require [clojure.string :as str]
            [parensail.platform.program :as program])
  (:import [java.nio ByteBuffer CharBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private budget (* 1024 1024))
(def ^:private output-limit 16000)

(defn tracker [] (atom {:files (sorted-map) :used 0}))

(defn- check-path [path]
  ;; A review key for an added directory can start with ../. It is never opened as a path.
  (when-not (and (string? path) (<= (count path) 4096) (not (str/blank? path))
                 (not (re-find #"[\p{Cntrl}]" path))
                 (let [parts (drop-while #{".."} (str/split path #"/" -1))]
                   (and (seq parts) (not-any? #{"" "." ".."} parts))))
    (throw (ex-info "Expected a relative file path." {}))))

(defn- snapshot [^String text room]
  (when (and text (<= (count text) room))
    (let [data (.getBytes text StandardCharsets/UTF_8)]
      (when (<= (alength data) room) data))))

(defn- entry [previous before after room]
  (let [created? (if previous (:created? previous) (nil? before))
        base (if previous (:base previous) (snapshot before room))
        same? (and base (= after (String. ^bytes base StandardCharsets/UTF_8)))
        latest (when (and (not same?) (or created? base))
                 (snapshot after (- room (count base))))]
    {:base base :created? created? :latest latest
     :size (+ (count base) (count latest))
     :status (cond same? :reverted
                   (nil? latest) :unavailable
                   created? :created
                   :else :modified)}))

(defn record! [tracker path before after]
  (check-path path)
  (when-not (and (or (nil? before) (string? before)) (string? after))
    (throw (ex-info "Expected text snapshots." {})))
  (swap! tracker
         (fn [{:keys [files used] :as state}]
           (let [previous (get files path)]
             (if (and (nil? previous) (>= (count files) 64))
               (assoc state :overflow true)
               (let [other (- used (:size previous 0))
                     change (entry previous before after (- budget other))]
                 (assoc state :files (assoc files path change) :used (+ other (:size change))))))))
  nil)

(defn- permissions [mode]
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                              (PosixFilePermissions/fromString mode))]))

(defn- write-input [path data]
  (with-open [out (Files/newByteChannel path #{StandardOpenOption/CREATE_NEW StandardOpenOption/WRITE}
                                        (permissions "rw-------"))]
    (when data
      (let [buf (ByteBuffer/wrap data)]
        (while (.hasRemaining buf) (.write out buf))))))

(defn- with-inputs [base latest f]
  ;; java.io.tmpdir belongs to the worker, outside the project. The parent
  ;; also cleans it when a worker closes or the client shuts down.
  (let [dir (Files/createTempDirectory "review-" (permissions "rwx------"))
        a (.resolve dir "before") b (.resolve dir "after")]
    (try
      (write-input a base)
      (write-input b latest)
      (f (str a) (str b))
      (finally
        (try (Files/deleteIfExists a)
             (finally (try (Files/deleteIfExists b)
                           (finally (Files/deleteIfExists dir)))))))))

(defn- unified [a b]
  (let [builder (ProcessBuilder. ["/usr/bin/diff" "-au" "-L" "before" "-L" "after" a b])]
    (.clear (.environment builder))
    (.redirectError builder java.lang.ProcessBuilder$Redirect/DISCARD)
    (let [proc (program/start! builder)]
      (try
        (with-open [out (.getInputStream proc)]
          (let [data (.readNBytes out (inc output-limit))]
            (cond
              (> (alength data) output-limit)
              (let [chars (CharBuffer/allocate output-limit)]
                (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data) chars false)
                (str (.flip chars) "\n… [diff clipped]\n"))
              (= 1 (.waitFor proc)) (String. data StandardCharsets/UTF_8)
              :else (throw (ex-info "Unable to produce unified diff." {})))))
        (finally (.destroyForcibly proc))))))

(defn report
  ([tracker]
   (let [{:keys [files overflow]} @tracker]
     (cond-> (mapv (fn [[path change]] {:path path :status (:status change)}) files)
       overflow (conj {:path nil :status :unavailable :reason :file-limit}))))
  ([tracker path]
   (check-path path)
   (let [{:keys [base latest status]} (get-in @tracker [:files path])]
     (case status
       nil (throw (ex-info "No recorded change for this path." {}))
       :unavailable "Review unavailable: snapshot budget exceeded."
       :reverted "Reverted: no net changes."
       (if (and (= status :created) (zero? (count latest)))
         "Created empty file."
         (with-inputs base latest unified))))))
