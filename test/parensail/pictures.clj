(ns parensail.pictures
  "Image files for tests, made by the JDK."
  (:import [java.awt Color]
           [java.awt.image BufferedImage]
           [java.io ByteArrayOutputStream]
           [java.nio ByteBuffer]
           [java.util Base64 Random]
           [java.util.zip CRC32]
           [javax.imageio ImageIO]))

(defn picture
  "The bytes of an image. color is an RGB number, or :noise, which compresses badly."
  ^bytes [format width height color]
  (let [image (BufferedImage. width height BufferedImage/TYPE_INT_RGB)
        out (ByteArrayOutputStream.)]
    (if (= :noise color)
      (let [random (Random. 1)]
        (dotimes [y height] (dotimes [x width] (.setRGB image x y (.nextInt random 0x1000000)))))
      (doto (.createGraphics image) (.setColor (Color. (int color))) (.fillRect 0 0 width height) .dispose))
    (ImageIO/write image ^String format out)
    (.toByteArray out)))

(defn base64 [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn huge-png
  "A small file that declares many pixels."
  ^bytes [side]
  (let [^bytes data (picture "png" 1 1 0)
        crc (CRC32.)
        buffer (doto (ByteBuffer/wrap data) (.putInt 16 side) (.putInt 20 side))]
    (.update crc data 12 17)
    (.putInt buffer 29 (unchecked-int (.getValue crc)))
    data))

(defn webp
  "The header of a lossless WebP file, which is all that Parensail reads."
  ^bytes [width height]
  (let [buffer (doto (ByteBuffer/allocate 32) (.order java.nio.ByteOrder/LITTLE_ENDIAN))]
    (doto buffer
      (.put (.getBytes "RIFF")) (.putInt 24) (.put (.getBytes "WEBPVP8L")) (.putInt 12) (.put (byte 0x2f))
      (.putInt (bit-or (dec width) (bit-shift-left (dec height) 14))))
    (.array buffer)))
