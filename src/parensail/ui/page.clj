(ns parensail.ui.page
  "Read untrusted page text from an already bounded string. No resource loading."
  (:require [clojure.string :as str])
  (:import [java.io StringReader]
           [javax.swing.text.html HTML$Attribute HTMLEditorKit$ParserCallback]
           [javax.swing.text.html.parser ParserDelegator]))

(defn- clean [s]
  (-> s
      (str/replace #"\r\n?" "\n")
      ;; Terminal strings (including hyperlinks), CSI and short escape sequences.
      (str/replace #"(?:\x1b[\]PX^_]|[\x90\x98\x9d-\x9f])[^\x07\x1b\x9c\n]*(?:\x07|\x1b\\|\x9c)?" "")
      (str/replace #"(?:\x1b\[|\x9b)[0-?]*[ -/]*[@-~]|\x1b[ -/]*[@-Z\\-_a-z=<>]" "")
      (str/replace #"[\x00-\x08\x0b-\x1f\x7f-\x9f\u061c\u200b\u200e\u200f\u202a-\u202e\u2066-\u2069\ufeff]" "")))

(def ^:private blocks
  #{"p" "div" "h1" "h2" "h3" "h4" "h5" "h6" "pre" "li" "dt" "dd" "blockquote"
    "hr" "tr" "td" "th" "section" "main" "article" "header" "footer" "nav"})

(defn- boundary! [^StringBuilder out]
  (when (and (pos? (.length out)) (not= \newline (.charAt out (dec (.length out)))))
    (.append out \newline)))

(defn- html [body]
  (let [out (StringBuilder.)
        title (StringBuilder.)
        pending? (volatile! false)
        separate! (fn [] (when @pending? (boundary! out) (vreset! pending? false)))
        in-title? (volatile! false)
        hidden (volatile! 0)
        tag! (fn [tag closing?]
               (let [t (str tag)]
                 (when (and (zero? @hidden) (blocks t)) (vreset! pending? true))
                 (case t
                   ("script" "style" "nav") (vswap! hidden #(max 0 (+ % (if closing? -1 1))))
                   "title" (vreset! in-title? (not closing?))
                   "br" (when (zero? @hidden) (separate!) (.append out \newline))
                   nil)))
        callback (proxy [HTMLEditorKit$ParserCallback] []
                   (handleStartTag [tag _ _] (tag! tag false))
                   (handleEndTag [tag _] (tag! tag true))
                   (handleSimpleTag [tag attrs _]
                     (tag! tag (.isDefined attrs HTML$Attribute/ENDTAG)))
                   (handleText [chars _]
                     (when (zero? @hidden)
                       (if @in-title?
                         (.append title ^chars chars)
                         (do (separate!) (.append out ^chars chars))))))
        ;; Swing ignores style tags in body and unknown tags before an implied body.
        source (-> body
                   (str/replace #"(?i)<(/?)style(?=[\s/>])" "<$1script")
                   (str/replace #"(?i)<nav(?=[\s/>])" "<span></span><nav")
                   (str/replace "&apos;" "&#39;"))]
    (.parse (ParserDelegator.) (StringReader. source) callback true)
    {:title (not-empty (str/trim (clean (str title))))
     :text (clean (str out))}))

(defn extract
  "Extract inert text and an optional title. Reject known non-text input."
  [body content-type]
  (when-not (and (string? body) (or (nil? content-type) (string? content-type)))
    (throw (ex-info "Expected a string body and optional content type." {})))
  (when (str/includes? body "\u0000")
    (throw (ex-info "Cannot read binary page containing NUL." {})))
  (let [mime (some-> content-type (str/split #";" 2) first str/trim str/lower-case not-empty)]
    (cond
      (or (#{"text/html" "application/xhtml+xml"} mime)
          (and (nil? mime) (re-find #"(?i)^\s*<(?:!doctype\s+html|html|head|body|title|h[1-6]|p|div|article|pre|nav|script|style|main|section)\b" body)))
      (html body)
      (or (nil? mime) (str/starts-with? mime "text/")
          (re-matches #"application/(?:[^/]+\+)?(?:json|xml|markdown|javascript)" mime))
      {:text (clean body) :title nil}
      :else (throw (ex-info "Cannot read binary or unsupported page type." {})))))

(defn window
  "Slice extracted text by UTF-16 offset, allowing for pr-str escaping and map keys."
  [^String text offset]
  (when-not (and (string? text) (integer? offset) (<= 0 offset (count text))
                 (not (and (< 0 offset (count text))
                           (Character/isSurrogatePair (.charAt text (dec offset)) (.charAt text offset)))))
    (throw (ex-info "Use a valid UTF-16 page offset." {})))
  (loop [i (int offset), budget (- 12000 64)]
    (if (or (= i (count text)) (< budget 2))
      (cond-> {:text (subs text offset i) :offset offset}
        (< i (count text)) (assoc :next i))
      (let [cp (.codePointAt text i)
            width (Character/charCount cp)
            cost (case cp (8 9 10 12 13 34 92) 2 width)]
        (recur (+ i width) (- budget cost))))))
