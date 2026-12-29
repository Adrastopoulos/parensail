(ns parensail.ui.highlight
  "Colors for code. RSyntaxTextArea is a text area for Swing, but its tokenizers
  work without a window. This gives their tokens the styles of the theme."
  (:require [clojure.string :as str]
            [parensail.ui.theme :as theme])
  (:import [java.io File]
           [javax.swing.text Segment]
           [org.fife.ui.rsyntaxtextarea FileTypeUtil SyntaxConstants Token TokenMaker TokenMakerFactory TokenTypes]
           [org.jline.utils AttributedString AttributedStringBuilder]))

;; Names that the library does not know, by a file extension that it does.
(def ^:private aliases
  {"cljs" "clj" "cljc" "clj" "edn" "clj" "scm" "lisp" "mjs" "js" "cjs" "js" "mts" "ts" "cts" "ts"
   "jsonc" "json" "bash" "sh" "shell" "sh" "c++" "cpp" "csharp" "cs"})

(defn language
  "The language of a path or of the name in a code fence, or nil."
  [name]
  (let [file (peek (str/split (str name) #"/"))
        word (str/lower-case (or (peek (str/split (str file) #"\.")) ""))
        known #(when-not (= SyntaxConstants/SYNTAX_STYLE_NONE %) %)
        of-file #(known (.guessContentType (FileTypeUtil/get) (File. ^String %)))]
    (when (seq word)
      (or (of-file file)
          (of-file (str "x." (aliases word word)))
          (known ((set (.keySet (TokenMakerFactory/getDefaultInstance))) (str "text/" word)))))))

(def ^:private kinds
  (into {} (for [[kind types] {:comment [TokenTypes/COMMENT_EOL TokenTypes/COMMENT_MULTILINE TokenTypes/COMMENT_DOCUMENTATION
                                         TokenTypes/COMMENT_KEYWORD TokenTypes/COMMENT_MARKUP TokenTypes/MARKUP_COMMENT]
                               :keyword [TokenTypes/RESERVED_WORD TokenTypes/RESERVED_WORD_2 TokenTypes/LITERAL_BOOLEAN
                                         TokenTypes/MARKUP_TAG_NAME]
                               :call [TokenTypes/FUNCTION TokenTypes/DATA_TYPE TokenTypes/MARKUP_TAG_ATTRIBUTE]
                               :string [TokenTypes/LITERAL_STRING_DOUBLE_QUOTE TokenTypes/LITERAL_CHAR TokenTypes/LITERAL_BACKQUOTE
                                        TokenTypes/REGEX TokenTypes/MARKUP_TAG_ATTRIBUTE_VALUE
                                        TokenTypes/ERROR_STRING_DOUBLE TokenTypes/ERROR_CHAR]
                               :number [TokenTypes/LITERAL_NUMBER_DECIMAL_INT TokenTypes/LITERAL_NUMBER_FLOAT
                                        TokenTypes/LITERAL_NUMBER_HEXADECIMAL TokenTypes/ANNOTATION TokenTypes/PREPROCESSOR]}
                 type types]
             [type kind])))

(defn- segment [^String text]
  (Segment. (.toCharArray text) 0 (.length text)))

(defn- row [^TokenMaker maker theme text state]
  (let [out (AttributedStringBuilder.)]
    (loop [^Token token (.getTokenList maker (segment text) (int state) 0)]
      (when (and token (.isPaintable token))
        (.append out (.getLexeme token) (theme/style theme (kinds (.getType token))))
        (recur (.getNextToken token))))
    (.toAttributedString out)))

(defn lines
  "Consecutive lines of code with styles, so that a comment or string can go over
  several of them. The text itself does not change."
  [theme language texts]
  (if-not (and theme language)
    (mapv #(AttributedString. ^String %) texts)
    (let [maker (.getTokenMaker (TokenMakerFactory/getDefaultInstance) language)]
      (first (reduce (fn [[rows state] text]
                       [(conj rows (row maker theme text state)) (.getLastTokenTypeOnLine maker (segment text) (int state))])
                     [[] TokenTypes/NULL] texts)))))
