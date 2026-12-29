(ns parensail.session.media
  "Image bytes, which only the core holds. Reads them from what a person named,
  checks and shrinks them, and resolves references just before a model request."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.platform :as platform]
            [parensail.platform.program :as program]
            [parensail.session.history :as history]
            [parensail.workspace.process :as process])
  (:import [java.awt Color Graphics2D RenderingHints]
           [java.awt.geom AffineTransform]
           [java.awt.image BufferedImage]
           [java.io ByteArrayInputStream ByteArrayOutputStream File IOException]
           [java.lang ProcessBuilder$Redirect]
           [java.net URI]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64 HexFormat]
           [java.util.concurrent TimeUnit]
           [javax.imageio IIOImage ImageIO ImageReader ImageWriteParam ImageWriter]
           [javax.imageio.stream MemoryCacheImageInputStream MemoryCacheImageOutputStream]))

;; Without this, the first use of AWT adds an icon to the Dock.
(System/setProperty "java.awt.headless" "true")

(def ^:private input-limit (* 32 1024 1024))
(def ^:private pixel-limit 50000000)
(def ^:private side-limit 2000)
;; Endpoints limit the Base64 text, which has four characters for three bytes.
(def ^:private byte-limit (* 3 1024 1024))
(def ^:private request-bytes "Some endpoints accept 32 MB in total." (* 18 1024 1024))

(defn- refuse [text]
  (throw (ex-info text {})))

;; Formats

(defn- ascii [^bytes data from to]
  (if (<= to (alength data)) (String. data (int from) (int (- to from)) StandardCharsets/ISO_8859_1) ""))

(defn- media-type [^bytes data]
  (cond
    (= "\u0089PNG\r\n\u001a\n" (ascii data 0 8)) "image/png"
    (= "\u00ff\u00d8\u00ff" (ascii data 0 3)) "image/jpeg"
    (#{"GIF87a" "GIF89a"} (ascii data 0 6)) "image/gif"
    (and (= "RIFF" (ascii data 0 4)) (= "WEBP" (ascii data 8 12))) "image/webp"))

(defn- little ^ByteBuffer [^bytes data]
  (.order (ByteBuffer/wrap data) ByteOrder/LITTLE_ENDIAN))

(defn- webp-size [^bytes data]
  (let [buf (little data)
        u24 #(bit-and 0xffffff (.getInt buf (int %)))]
    (try
      (case (ascii data 12 16)
        "VP8X" [(inc (u24 24)) (inc (bit-shift-right (.getInt buf 26) 8))]
        "VP8L" (let [bits (.getInt buf 21)]
                 (when (= 0x2f (.get buf 20))
                   [(inc (bit-and 0x3fff bits)) (inc (bit-and 0x3fff (bit-shift-right bits 14)))]))
        "VP8 " (when (= 0x2a019d (u24 23))
                 [(bit-and 0x3fff (.getShort buf 26)) (bit-and 0x3fff (.getShort buf 28))])
        nil)
      (catch IndexOutOfBoundsException _ nil))))

(defn- fits? [^bytes data width height]
  (and (<= (alength data) byte-limit) (<= (max width height) side-limit)))

(defn- complete-webp?
  "Whether the parts of the file fit in it and one of them has pixels. A provider
  that refuses an image would refuse every later request of the conversation."
  [^bytes data]
  (let [buf (little data)
        end (min (alength data) (+ 8 (Integer/toUnsignedLong (.getInt buf 4))))]
    (loop [at 12, pixels? false]
      (if (> (+ at 8) end)
        (and pixels? (>= at end))
        (let [size (Integer/toUnsignedLong (.getInt buf (int (+ at 4))))
              next (+ at 8 size)]
          (and (<= next end)
               (recur (+ next (bit-and size 1))
                      (or pixels? (and (> size 10) (contains? #{"VP8 " "VP8L" "ANMF"} (ascii data at (+ at 4))))))))))))

(defn- check-webp [^bytes data]
  (let [[width height] (webp-size data)]
    (when-not (and width (pos? width) (pos? height) (complete-webp? data)) (refuse "The WebP image is damaged."))
    ;; The JDK cannot decode this format.
    (when-not (fits? data width height)
      (refuse (str "This WebP image is " width "×" height " and " (quot (alength data) 1024)
                   " KiB. Parensail cannot shrink WebP. Convert it to PNG or JPEG, or use at most "
                   side-limit " px and 3 MiB.")))
    [data "image/webp" width height]))

(defn- exif-orientation
  "The way a camera was held, 1 to 8. A decoder ignores it."
  [^bytes data]
  (try
    (loop [at 2]
      (let [buf (ByteBuffer/wrap data)
            marker (bit-and 0xffff (.getShort buf at))
            size (bit-and 0xffff (.getShort buf (+ at 2)))]
        (cond
          (and (= 0xffe1 marker) (= "Exif\u0000\u0000" (ascii data (+ at 4) (+ at 10))))
          (let [start (+ at 10)
                buf (.order buf (if (= "II" (ascii data start (+ start 2))) ByteOrder/LITTLE_ENDIAN ByteOrder/BIG_ENDIAN))
                table (+ start (.getInt buf (+ start 4)))
                entries (bit-and 0xffff (.getShort buf table))
                value (some #(let [entry (+ table 2 (* 12 %))]
                               (when (= 0x112 (.getShort buf entry)) (.getShort buf (+ entry 8))))
                            (range entries))]
            (if (and value (<= 1 value 8)) value 1))
          ;; Image data starts here.
          (or (not (<= 0xffc0 marker 0xfffe)) (= 0xffda marker)) 1
          :else (recur (+ at 2 size)))))
    (catch RuntimeException _ 1)))

;; Pixels

(defn- decode
  "Returns the width and height of the file, and its pixels, with some left out if
  it is far larger than the limit. Checks the size before it decodes anything."
  [data ^String type]
  (let [^ImageReader reader (.next (ImageIO/getImageReadersByMIMEType type))]
    (try
      (with-open [in (MemoryCacheImageInputStream. (ByteArrayInputStream. data))]
        (.setInput reader in false true)
        (let [width (.getWidth reader 0)
              height (.getHeight reader 0)
              ;; A GIF can declare a screen that is larger than its first frame.
              [width height] (if (= type "image/gif")
                               (let [buf (little data)]
                                 [(max width (bit-and 0xffff (.getShort buf 6))) (max height (bit-and 0xffff (.getShort buf 8)))])
                               [width height])]
          (when (> (*' width height) pixel-limit)
            (refuse (str "The image is " width "×" height ". Images can have up to 50 million pixels.")))
          (let [step (max 1 (quot (max width height) (* 2 side-limit)))
                param (doto (.getDefaultReadParam reader) (.setSourceSubsampling step step 0 0))]
            [width height (.read reader 0 param)])))
      (catch clojure.lang.ExceptionInfo e (throw e))
      ;; A damaged file can fail anywhere in a decoder.
      (catch Exception e (throw (ex-info "The image is damaged or has an unsupported color format." {} e)))
      (finally (.dispose reader)))))

(defn- draw ^BufferedImage [^BufferedImage image width height ^AffineTransform transform type]
  (let [result (BufferedImage. width height type)
        ^Graphics2D graphics (.createGraphics result)]
    (.setRenderingHint graphics RenderingHints/KEY_INTERPOLATION RenderingHints/VALUE_INTERPOLATION_BILINEAR)
    (when (= type BufferedImage/TYPE_INT_RGB)
      (.setColor graphics Color/WHITE)
      (.fillRect graphics 0 0 width height))
    (.drawImage graphics image transform nil)
    (.dispose graphics)
    result))

(defn- scale ^BufferedImage [^BufferedImage image side]
  (let [width (.getWidth image)
        height (.getHeight image)
        ;; One large step would skip pixels and make text unreadable.
        ratio (max 0.5 (min 1.0 (/ (double side) (max width height))))
        size #(max 1 (Math/round (* ratio (double %))))
        type (if (.hasAlpha (.getColorModel image)) BufferedImage/TYPE_INT_ARGB BufferedImage/TYPE_INT_RGB)]
    (if (= 1.0 ratio)
      image
      (let [w (size width) h (size height)]
        (recur (draw image w h (AffineTransform/getScaleInstance (/ (double w) width) (/ (double h) height)) type) side)))))

(defn- turn-upright ^BufferedImage [^BufferedImage image orientation]
  (let [w (.getWidth image)
        h (.getHeight image)
        [a b c d e f] (case (int orientation)
                        2 [-1 0 0 1 w 0], 3 [-1 0 0 -1 w h], 4 [1 0 0 -1 0 h], 5 [0 1 1 0 0 0]
                        6 [0 1 -1 0 h 0], 7 [0 -1 -1 0 h w], 8 [0 -1 1 0 0 w] nil)]
    (if-not a
      image
      (let [sideways? (>= orientation 5)]
        (draw image (if sideways? h w) (if sideways? w h)
              (AffineTransform. (double a) (double b) (double c) (double d) (double e) (double f))
              BufferedImage/TYPE_INT_RGB)))))

(defn- encode ^bytes [^BufferedImage image ^String type quality]
  (let [^ImageWriter writer (.next (ImageIO/getImageWritersByMIMEType type))
        param (.getDefaultWriteParam writer)
        out (ByteArrayOutputStream.)
        ;; JPEG has no transparency.
        image (if quality (draw image (.getWidth image) (.getHeight image) (AffineTransform.) BufferedImage/TYPE_INT_RGB) image)]
    (when quality
      (.setCompressionMode param ImageWriteParam/MODE_EXPLICIT)
      (.setCompressionQuality param (float quality)))
    (try
      (with-open [stream (MemoryCacheImageOutputStream. out)]
        (.setOutput writer stream)
        (.write writer nil (IIOImage. image nil nil) param))
      (finally (.dispose writer)))
    (.toByteArray out)))

(defn- shrink [image type]
  (let [jpeg (map #(vector "image/jpeg" %) [0.85 0.6])
        choices (if (= type "image/jpeg") jpeg (cons ["image/png" nil] jpeg))]
    (or (some (fn [side]
                (let [image (scale image side)
                      width (.getWidth image)
                      height (.getHeight image)]
                  (some (fn [[type quality]]
                          (let [data (encode image type quality)]
                            (when (fits? data width height) [data type width height])))
                        choices)))
              [side-limit 1400 1000])
        (refuse "The image cannot be made small enough."))))

(defn- sha256 [^bytes data]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") data)))

(defn prepare
  "Checks an image file and makes it small enough for a model. Returns its :ref
  and :bytes. The first bytes decide the format, not a name or a declared type."
  [^bytes data]
  (when (> (alength data) input-limit) (refuse "An image file can have up to 32 MiB."))
  (let [type (or (media-type data) (refuse "This is not a PNG, JPEG, GIF or WebP image."))
        [data type width height]
        (if (= type "image/webp")
          (check-webp data)
          (let [[width height image] (decode data type)]
            (if (fits? data width height)
              [data type width height]
              (shrink (cond-> image (= type "image/jpeg") (turn-upright (exif-orientation data))) type))))]
    {:ref {:image (sha256 data) :media-type type :width width :height height} :bytes data}))

;; Sources. Nothing that the live process or a worker can call takes a path here.

(defn- read-start [^File file size]
  (with-open [in (io/input-stream file)] (.readNBytes in (int size))))

(defn image-file? [path]
  (let [file (io/file path)]
    (try (boolean (and (.isFile file) (media-type (read-start file 16))))
         (catch IOException _ false))))

(defn read-file
  "Reads an image file that the person named."
  [path]
  (let [file (io/file path)]
    (when-not (.isFile file) (refuse (str "No image file at " path)))
    (try (prepare (read-start file (inc input-limit)))
         (catch IOException e (throw (ex-info (str "Cannot read " path) {} e)))
         (catch clojure.lang.ExceptionInfo e (throw (ex-info (str (.getName file) ": " (ex-message e)) {} e))))))

(defn- absolute-path [^String word]
  (cond
    (str/starts-with? word "/") word
    (str/starts-with? word "~/") (str (System/getProperty "user.home") (subs word 1))
    (str/starts-with? word "file:///") (try (.getPath (URI. word)) (catch java.net.URISyntaxException _ nil))))

(defn- unquoted [word]
  (str/replace word #"'([^']*)'|\\(.)" (fn [[_ quoted escaped]] (or quoted escaped))))

(defn paths
  "Readings of pasted text as absolute file paths, or nil if it is other text.
  Terminals quote a dragged path as for a shell. A copied path is not quoted."
  [text]
  (let [text (str/trim text)
        ;; Prose has no path at its start. A quantifier that never gives back keeps the stack small.
        words (when (re-find #"^(?:[/~'\\]|file:)" text) (re-seq #"(?:[^\s\\']++|\\.|'[^']*+')++" text))
        dragged (map (comp absolute-path unquoted) words)]
    (not-empty (cond-> []
                 (and (absolute-path text) (not (str/includes? text "\n"))) (conj [(absolute-path text)])
                 (and (seq dragged) (every? some? dragged)) (conj (vec dragged))))))

(defn clipboard!
  "Reads the image on the clipboard. Call it only for a key that the person pressed."
  []
  (let [dir (Files/createTempDirectory "parensail-clip" (make-array FileAttribute 0)) ; only for this user
        file (.toFile (.resolve dir "image.png"))
        {:keys [argv env]} (platform/clipboard-image file)
        builder (doto (ProcessBuilder. ^java.util.List argv)
                  (.redirectError ProcessBuilder$Redirect/DISCARD))]
    (.retainAll (.keySet (.environment builder)) (set env))
    (try
      (let [^Process proc (process/launch! #(program/start! builder))]
        ;; The system can ask the person first whether this may read the clipboard.
        (try (when-not (.waitFor proc 30 TimeUnit/SECONDS) (refuse "The clipboard did not answer."))
             (when-not (.isFile file)
               (refuse (or (not-empty (str/trim (slurp (.getInputStream proc)))) "The clipboard has no image.")))
             (finally (process/terminate! proc))))
      (prepare (read-start file (inc input-limit)))
      (catch IOException e (throw (ex-info "Cannot read the clipboard." {} e)))
      (finally (io/delete-file file true) (io/delete-file (.toFile dir) true)))))

(defn from-base64 [^String text]
  (when (> (count text) (* 2 input-limit)) (refuse "An image file can have up to 32 MiB."))
  (try (prepare (.decode (Base64/getDecoder) text))
       (catch IllegalArgumentException _ (refuse "Invalid Base64 image data."))))

;; The images of one conversation

(defn open-store
  "The images that a conversation may refer to. directory is nil for one that is
  not saved. staged holds what the person attached to a draft, by SHA-256. It is
  written only with a message that refers to it."
  [directory staged]
  {:directory directory :staged (or staged (atom {})) :own (atom {})})

(defn add!
  "Adds a prepared image to a map in an atom, and returns its reference."
  [images {:keys [ref] :as image}]
  (swap! images update (:image ref) #(or % image))
  ref)

(defn attach!
  "Puts a prepared image beside the result of the cell that has this atom."
  [{:keys [own]} attached image]
  (when (>= (count @attached) attachment/result-limit)
    (throw (ex-info (str "One result can have up to " attachment/result-limit " images.") {})))
  (let [ref (add! own image)]
    (swap! attached conj ref)
    ref))

(defn known? [{:keys [own staged]} ref]
  (boolean (some #(= ref (:ref (get @% (:image ref)))) [own staged])))

(defn- read-saved [directory {:keys [image]}]
  (try
    (let [data (with-open [in (Files/newInputStream (.toPath (io/file directory image))
                                                    (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
                 (.readNBytes in (inc byte-limit)))]
      (when (= image (sha256 data)) data))
    (catch IOException _ nil)))

(defn- bytes-of ^bytes [{:keys [own staged directory]} {:keys [image] :as ref}]
  (or (:bytes (get @own image))
      (:bytes (get @staged image))
      (when directory (read-saved directory ref))))

(defn restore!
  "Accepts the references of saved messages. source is the directory of the
  conversation that they come from. A fork can have another one."
  [{:keys [own directory]} source messages]
  (doseq [{:keys [image] :as ref} (distinct (mapcat :images messages))]
    (when (and source (not= source directory) (not (.exists (io/file directory image))))
      (when-let [data (read-saved source ref)] (history/save-image! directory image data)))
    (add! own {:ref ref})))

(defn persist!
  "Keeps the images of messages. Call it before the journal refers to them."
  [{:keys [own staged directory]} messages]
  (doseq [{:keys [image]} (mapcat :images messages)
          :let [{:keys [ref bytes] :as found} (or (get @own image) (get @staged image))]]
    (when (and bytes directory) (history/save-image! directory image bytes))
    (when found (swap! own assoc image (if directory {:ref ref} found)))
    (swap! staged dissoc image)))

(defn- length [{:keys [own staged directory]} {:keys [image]}]
  (if-let [^bytes data (some #(:bytes (get @% image)) [own staged])]
    (alength data)
    (if directory (.length (io/file directory image)) 0)))

(defn room-used
  "The shares of one request that the images of messages take, by number and by bytes."
  [store messages]
  (let [images (mapcat :images messages)]
    [(/ (double (count images)) attachment/request-limit)
     (/ (double (transduce (map #(length store %)) + images)) request-bytes)]))

(defn- unsent [n reason]
  (when (pos? n)
    (str "[ERROR: " n (if (= 1 n) " image of this message was" " images of this message were") " not sent. " reason
         " You cannot see " (if (= 1 n) "it" "them") ".]")))

(defn- note [content texts]
  (str/join "\n" (cond->> (remove nil? texts) (not (str/blank? content)) (cons content))))

(defn- resolve-message
  "Replaces the references of one message, newest first. room is what later
  messages left: a number of images and of bytes."
  [store {:keys [images content] :as message} room]
  (loop [left (rseq images), kept (), missing 0, [n size] room]
    (let [data (when (and (seq left) (pos? n)) (bytes-of store (first left)))]
      (cond
        (and (seq left) (pos? n) (nil? data)) (recur (next left) kept (inc missing) [n size])
        (and data (<= (alength data) size))
        (recur (next left)
               (conj kept {:media-type (:media-type (first left)) :data (.encodeToString (Base64/getEncoder) data)})
               missing [(dec n) (- size (alength data))])
        :else
        (let [older (count left)
              texts [(unsent older (str "One request holds up to " attachment/request-limit " images and "
                                        (quot request-bytes (* 1024 1024)) " MB of them. Attach fewer at a time."))
                     (unsent missing "The saved file is gone.")]]
          [(cond-> (dissoc message :images)
             (some some? texts) (assoc :content (note content texts))
             (seq kept) (assoc :images (vec kept)))
           ;; Keep a contiguous range of the newest images.
           (if (pos? older) [0 0] [n size])
           (boolean (some some? texts))])))))

(defn resolve-images
  "Messages for a provider, whose images have :data in place of a reference. Text
  replaces what does not fit in a request."
  [store messages]
  (if (not-any? :images messages)
    messages
    (let [[resolved _ changed]
          (reduce (fn [[resolved room changed] i]
                    (let [message (nth messages i)]
                      (if (:images message)
                        (let [[message room changed?] (resolve-message store message room)]
                          [(conj resolved message) room (if changed? i changed)])
                        [(conj resolved message) room changed])))
                  [() [attachment/request-limit request-bytes] nil]
                  (range (dec (count messages)) -1 -1))]
      ;; Native reasoning is valid only after the original preceding messages.
      (into [] (map-indexed (fn [i message] (if (and changed (> i changed)) (with-meta message nil) message))) resolved))))

(defn for-model
  "Messages as a provider gets them, with their context and the data of their images."
  [store messages]
  (resolve-images store (mapv attachment/expand messages)))
