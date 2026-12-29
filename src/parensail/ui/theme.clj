(ns parensail.ui.theme
  "Styles by meaning. Text takes its hues from the terminal's own palette. A shade
  needs the colors that the core read from the terminal, so without them the
  faint attribute stands in and nothing gets a background. No theme is no color."
  (:require [clojure.string :as str])
  (:import [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(def ^:private ^AttributedStyle plain AttributedStyle/DEFAULT)

(defn- hue ^AttributedStyle [index]
  (.foreground plain (int index)))

(defn- channels [rgb]
  (map #(bit-and 255 (bit-shift-right rgb %)) [16 8 0]))

(defn- mix
  "The color a part of the way between two colors."
  [from to part]
  (reduce (fn [rgb [a b]] (+ (* 256 rgb) (Math/round (+ (* (- 1.0 part) a) (* (double part) b)))))
          0 (map vector (channels from) (channels to))))

(defn- dark? [rgb]
  (< (reduce + (map * [0.299 0.587 0.114] (channels rgb))) 128))

(defn theme
  "Styles for a terminal with the text color fg and background bg, as 0xRRGGBB."
  [{:keys [fg bg]}]
  (let [faint (.faint plain)
        base {:text plain :bright plain :strong (.bold plain) :muted faint :dim faint
              :accent (hue AttributedStyle/YELLOW) :code (hue AttributedStyle/CYAN)
              :good (hue AttributedStyle/GREEN) :bad (hue AttributedStyle/RED) :warn (hue AttributedStyle/YELLOW)
              :keyword (hue AttributedStyle/MAGENTA) :call (hue AttributedStyle/BLUE)
              :string (hue AttributedStyle/GREEN) :number (hue AttributedStyle/YELLOW) :comment faint
              :band plain :added plain :removed plain}]
    (if-not (and fg bg)
      base
      (let [ink #(.foregroundRgb plain (int %))
            shade #(.backgroundRgb plain (int (mix bg %1 %2)))
            night? (dark? bg)
            ^AttributedStyle bright (ink (mix fg (if night? 0xffffff 0) 0.5))]
        (assoc base
               :bright bright
               :strong (.bold bright)
               :muted (ink (mix fg bg 0.32))
               :dim (ink (mix fg bg 0.5))
               :comment (ink (mix fg bg 0.5))
               :accent (ink (if night? 0xe5a672 0xa8541b))
               :band (shade fg 0.08)
               :added (shade 0x3fb950 0.13)
               :removed (shade 0xf85149 0.13))))))

;; Every bit that a color can use, as an index or as RGB.
(def ^:private color-bits
  (for [styles [[(.foreground plain 255) (.foregroundRgb plain 0xffffff)]
                [(.background plain 255) (.backgroundRgb plain 0xffffff)]]]
    (reduce bit-or (map #(.getStyle ^AttributedStyle %) styles))))

(defn- merged ^AttributedStyle [^AttributedStyle below ^AttributedStyle above]
  ;; An index must replace the whole RGB color below it, and the reverse.
  (let [replaced (reduce (fn [mask bits] (if (zero? (bit-and bits (.getStyle above))) mask (bit-or mask bits)))
                         (.getMask above) color-bits)]
    (AttributedStyle. (bit-or (bit-and-not (.getStyle below) replaced) (.getStyle above))
                      (bit-or (bit-and-not (.getMask below) replaced) (.getMask above)))))

(defn over
  "Style, with every attribute that the named style sets."
  ^AttributedStyle [style theme key]
  (if-let [top (get theme key)] (merged style top) style))

(defn style ^AttributedStyle [theme key]
  (over plain theme key))

(defn line
  "One row of [text key] spans. Text can also be an attributed string, which
  keeps its own styles."
  ^AttributedString [theme & spans]
  (let [out (AttributedStringBuilder.)]
    (doseq [[^CharSequence text key] spans :when (and text (pos? (.length text)))]
      (if (instance? AttributedString text)
        (.append out ^AttributedString text)
        (.append out text (style theme key))))
    (.toAttributedString out)))

(defn columns ^long [text]
  (.columnLength (if (instance? AttributedString text) ^AttributedString text (AttributedString. ^String text))))

(defn clip
  "Text, a string, cut to width columns with an ellipsis."
  [^String text width]
  (let [row (AttributedString. text)]
    (cond
      (<= (.columnLength row) width) text
      (pos? width) (str (.columnSubSequence row 0 (int (dec width))) "…")
      :else "")))

(defn clip-row
  "An attributed row cut to width columns with an ellipsis."
  ^AttributedString [^AttributedString row width]
  (if (<= (.columnLength row) width)
    row
    (line nil [(.columnSubSequence row 0 (int (max 0 (dec width))))] ["…"])))

(defn fill
  "The row on a background that reaches width columns, below the row's own styles."
  ^AttributedString [theme key ^AttributedString row width]
  (let [out (AttributedStringBuilder.)
        ground (style theme key)]
    (loop [start 0]
      (when (< start (.length row))
        (let [end (.runLimit row start)]
          (.append out (.subSequence (.toString row) start end) (merged ground (.styleAt row start)))
          (recur end))))
    (.append out (.repeat " " (int (max 0 (- width (.columnLength row))))) ground)
    (.toAttributedString out)))

(defn ansi
  "The row with escape codes. AttributedString/toAnsi would write box drawing as ASCII."
  [^AttributedString row]
  (loop [start 0 out (StringBuilder.)]
    (if (= start (.length row))
      (str out)
      (let [end (.runLimit row start)
            style (.styleAt row start)
            text (.subSequence (.toString row) start end)]
        (recur end (if (= style plain)
                     (.append out text)
                     (doto out (.append "\033[") (.append (.toAnsi style)) (.append "m") (.append text) (.append "\033[0m"))))))))

(defn paint
  "Text with the escape codes of a style, line by line."
  [theme key text]
  (if theme
    (str/join "\n" (map #(ansi (line theme [% key])) (str/split (str text) #"\n" -1)))
    (str text)))
