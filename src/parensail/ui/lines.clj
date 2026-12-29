(ns parensail.ui.lines
  "Draws lines with Unicode characters. JLine replaces them by letters of an old
  character set, which some terminals show as rows of q, or else by + and -. So
  the text carries them past JLine as characters that no text can contain."
  (:require [clojure.string :as str])
  (:import [java.io FilterOutputStream OutputStream]
           [java.lang.reflect InvocationHandler InvocationTargetException Method Proxy]
           [org.jline.terminal Terminal]))

(def ^:private lines "─│┌┐└┘├┤┬┴┼")
;; Unicode reserves this range for the inside of programs. Each character takes one column.
(def ^:private carriers (apply str (map char (range 0xFDD0 (+ 0xFDD0 (count lines))))))

(def ^:private carried (zipmap lines carriers))
(def ^:private drawn (zipmap carriers lines))

(defn carry "Before JLine renders a text." [text] (str/escape text carried))
(defn draw "In a text that JLine rendered." [text] (str/escape text drawn))

(defn- draw-bytes!
  "The same in UTF-8, where each of these characters has three bytes."
  [^bytes data]
  (dotimes [i (- (alength data) 2)]
    (when (and (= (aget data i) (unchecked-byte 0xEF)) (= (aget data (inc i)) (unchecked-byte 0xB7)))
      (when-let [line (drawn (char (+ 0xFDC0 (bit-and (aget data (+ i 2)) 0x3F))))]
        (System/arraycopy (.getBytes (str line) "UTF-8") 0 data i 3))))
  data)

(defn- stream ^OutputStream [^OutputStream out]
  (proxy [FilterOutputStream] [out]
    (write
      ([data] (if (bytes? data) (.write out (bytes (draw-bytes! (aclone (bytes data))))) (.write out (int data))))
      ([data from n]
       (.write out (bytes (draw-bytes! (java.util.Arrays/copyOfRange (bytes data) (int from) (int (+ from n))))))))))

(defn terminal
  "The terminal for JLine's Display, which writes each frame to it at once."
  ^Terminal [^Terminal terminal]
  (let [output (stream (.output terminal))]
    (Proxy/newProxyInstance
     (.getClassLoader Terminal) (into-array Class [Terminal])
     (reify InvocationHandler
       (invoke [_ _ method arguments]
         (if (= "output" (.getName ^Method method))
           output
           (try (.invoke ^Method method terminal arguments)
                (catch InvocationTargetException e (throw (.getCause e))))))))))
