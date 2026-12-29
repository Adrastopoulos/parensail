(ns parensail.session.media-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.media :as media]
            [parensail.pictures :refer [base64 huge-png picture webp]])
  (:import [java.io ByteArrayInputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [javax.imageio ImageIO]))

(defn- size [{:keys [ref]}] [(:media-type ref) (:width ref) (:height ref)])

(deftest the-first-bytes-decide-whether-a-file-is-an-image
  (let [dir (.toFile (Files/createTempDirectory "media" (make-array FileAttribute 0)))
        file (fn [name ^bytes data] (let [f (io/file dir name)] (io/copy data f) f))]
    (try
      (doseq [[name data expected] [["a.txt" (picture "png" 40 30 0xff) ["image/png" 40 30]]
                                    ["b.png" (picture "jpeg" 40 30 0xff) ["image/jpeg" 40 30]]
                                    ["c" (picture "gif" 40 30 0xff) ["image/gif" 40 30]]
                                    ["d.webp" (webp 640 480) ["image/webp" 640 480]]]
              :let [read-back (media/read-file (file name data))]]
        (is (= expected (size read-back)))
        (is (= (seq data) (seq (:bytes read-back))) "A small image stays as it is."))
      (let [fake (file "fake.png" (.getBytes "not an image, whatever its name says"))]
        (is (not (media/image-file? fake)))
        (is (thrown-with-msg? Exception #"fake.png: This is not a PNG" (media/read-file fake))))
      (is (thrown-with-msg? Exception #"damaged"
                            (media/read-file (file "cut.png" (java.util.Arrays/copyOf (picture "png" 400 300 :noise) 200)))))
      (is (thrown-with-msg? Exception #"No image file" (media/read-file (io/file dir "missing.png"))))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))

(deftest a-large-image-shrinks-to-what-endpoints-accept
  (let [limit (* 4 1024 1024)]
    (is (= ["image/png" 2000 1000] (size (media/prepare (picture "png" 3000 1500 0xff0000)))))
    (is (= ["image/jpeg" 500 2000] (size (media/prepare (picture "jpeg" 1500 6000 0xff0000)))))
    (let [data (picture "png" 1600 1600 :noise)
          {:keys [bytes] :as small} (media/prepare data)]
      (is (> (count (base64 data)) limit))
      (is (<= (count (base64 bytes)) limit))
      (is (= ["image/jpeg" 1600 1600] (size small))))))

(deftest a-shrunk-photo-stays-upright
  (let [photo (picture "jpeg" 3000 1500 0xff0000)
        ;; An Exif block that says: turn a quarter to the right.
        exif (byte-array (map unchecked-byte (concat [0xff 0xe1 0 34] (.getBytes "Exif") [0 0] (.getBytes "MM") [0 42 0 0 0 8 0 1]
                                                     [1 0x12 0 3 0 0 0 1 0 6 0 0] [0 0 0 0])))
        turned (byte-array (concat (take 2 photo) exif (drop 2 photo)))
        {:keys [bytes] :as result} (media/prepare turned)
        decoded (ImageIO/read (ByteArrayInputStream. bytes))]
    (is (= ["image/jpeg" 1000 2000] (size result)))
    (is (= [1000 2000] [(.getWidth decoded) (.getHeight decoded)]))))

(deftest an-image-that-would-need-too-much-memory-is-refused-before-it-is-decoded
  (let [bomb (huge-png 60000)]
    (is (< (alength bomb) 1000))
    (is (thrown-with-msg? Exception #"60000×60000" (media/prepare bomb))))
  (is (thrown-with-msg? Exception #"cannot shrink WebP" (media/prepare (webp 4000 3000)))))

(deftest a-webp-image-must-be-complete
  (let [data (.decode (java.util.Base64/getDecoder) "UklGRiIAAABXRUJQVlA4IBYAAAAwAQCdASoBAAEADsD+JaQAA3AAAAAA")
        cut #(java.util.Arrays/copyOf data (int %))]
    (is (= ["image/webp" 1 1] (size (media/prepare data))))
    (doseq [n [30 40 41]] (is (thrown-with-msg? Exception #"WebP image is damaged" (media/prepare (cut n)))))
    (testing "a header that promises pixels"
      (is (thrown-with-msg? Exception #"WebP image is damaged"
                            (media/prepare (byte-array (concat (.getBytes "RIFF") [22 0 0 0] (.getBytes "WEBPVP8X") [10 0 0 0] (repeat 10 0)))))))))

(deftest a-long-word-does-not-exhaust-the-stack
  (doseq [text [(str "/" (apply str (repeat 200000 "x"))) (apply str (repeat 200000 "x")) (str "/" (apply str (repeat 2000 "\\x")))]]
    (is (some? (try [(media/paths text)] (catch StackOverflowError _ nil))))))

(deftest only-text-that-is-nothing-but-absolute-paths-can-name-files
  (let [home (System/getProperty "user.home")]
    (doseq [[text expected] [["/tmp/a.png" [["/tmp/a.png"] ["/tmp/a.png"]]]
                             ["/tmp/my\\ shot.png " [["/tmp/my\\ shot.png"] ["/tmp/my shot.png"]]]
                             ["'/tmp/my shot.png'" [["/tmp/my shot.png"]]]
                             ["/tmp/my shot.png" [["/tmp/my shot.png"]]]
                             ["~/a.png /tmp/b.png" [[(str home "/a.png /tmp/b.png")] [(str home "/a.png") "/tmp/b.png"]]]
                             ["file:///tmp/a%20b.png" [["/tmp/a b.png"] ["/tmp/a b.png"]]]]]
      (is (= expected (media/paths text)) text))
    (doseq [text ["" "a.png" "../a.png" "look at /tmp/a.png" "it's" "http://example.org/a.png"]]
      (is (nil? (media/paths text)) text))))

(defn- message [store color]
  {:role "user" :content (str "Shade " color) :images [(media/add! (:own store) (media/prepare (picture "png" 4 4 color)))]})

(deftest images-beyond-the-limit-are-an-error-that-the-model-sees
  (let [store (media/open-store nil nil)
        messages (into [] (mapcat (fn [i] [(message store i) (with-meta {:role "assistant" :content "ok"} {:native i})])) (range 103))
        sent (media/resolve-images store messages)]
    (is (= (mapv #(base64 (picture "png" 4 4 %)) (range 3 103)) (mapv :data (mapcat :images sent))))
    (is (= (count messages) (count sent)))
    (doseq [i (range 3)]
      (is (str/includes? (:content (nth sent (* 2 i))) "[ERROR: 1 image of this message was not sent.")))
    (is (= "Shade 3" (:content (nth sent 6))))
    (testing "reasoning is valid only after unchanged messages"
      (is (empty? (keep (comp :native meta) sent))))
    (testing "without a limit in the way nothing changes"
      (is (= [0 1] (keep (comp :native meta) (media/resolve-images store (subvec messages 0 4))))))))
