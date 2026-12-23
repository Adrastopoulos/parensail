(ns parensail.repl.wire
  (:require [clojure.data.json :as json])
  (:import [java.io DataInputStream DataOutputStream]
           [java.nio.charset StandardCharsets]))

;; One evaluation can issue several synchronous requests before its final value.
;; The worker is untrusted: never read Clojure forms or allocate an unbounded line.
(defn- frame-size [size]
  (when-not (<= 1 size (* 4 1024 1024))
    (throw (ex-info "REPL message outside the 4 MiB limit." {})))
  size)

(defn send! [^DataOutputStream out value]
  (let [buf (.getBytes (json/write-str value :escape-unicode false) StandardCharsets/UTF_8)]
    (.writeInt out (frame-size (alength buf)))
    (.write out buf)
    (.flush out)))

(defn receive! [^DataInputStream in]
  (let [buf (byte-array (frame-size (.readInt in)))]
    (.readFully in buf)
    (json/read-str (String. buf StandardCharsets/UTF_8) :extra-data-fn json/on-extra-throw)))
