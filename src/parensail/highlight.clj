(ns parensail.highlight
  "Colors for one line of code. It knows comments, strings, numbers and common
  keywords, not grammar, so a line inside a longer string or comment can be wrong."
  (:require [clojure.string :as str]
            [parensail.theme :as theme])
  (:import [org.jline.utils AttributedString AttributedStringBuilder]))

(def ^:private families
  (into {} (for [[family names] {:hash "py python rb ruby sh bash zsh shell yaml yml toml tf hcl nix dockerfile make makefile r pl"
                                 :slash "js jsx mjs ts tsx javascript typescript java kt kts kotlin go rs rust c h cc cpp hpp cs swift scala php proto groovy gradle json jsonc"
                                 :dash "sql lua hs haskell"
                                 :lisp "clj cljs cljc edn clojure lisp el scm"}
                 name (str/split names #" ")]
             [name family])))

(def ^:private keywords
  (into #{} (str/split (str "and as async await begin break case catch class const continue data def default defer del do elif else"
                            " end enum except export extends false finally fn for from fun func function go if impl implements import"
                            " in interface is lambda let local match mod module mut new nil none None not null object or override"
                            " package pass private protected pub public raise return select self static struct super switch then this"
                            " throw throws trait true True False try type union until use val var void when where while with yield"
                            " SELECT FROM WHERE INSERT INTO UPDATE DELETE SET JOIN LEFT INNER ON GROUP ORDER BY LIMIT CREATE TABLE"
                            " ALTER DROP AND OR NOT NULL AS IN WITH VALUES"
                            " defn defn- defmacro defmulti defmethod defonce defprotocol defrecord deftest deftype ns cond condp"
                            " if-let if-not when-let when-not loop recur doseq dotimes require quote -> ->> some-> some->> cond->")
                       #" ")))

(def ^:private lexers
  (let [string "\"(?:\\\\.|[^\"\\\\])*\"?"
        quoted "|'(?:\\\\.|[^'\\\\])*'|`[^`]*`"
        number "(?<![\\w.])\\d[\\w.]*"
        word "[\\p{L}_$][\\w$]*"
        lexer (fn [comment string word] (re-pattern (str "(" comment ")|(" string ")|(" number ")|(" word ")")))]
    {:hash (lexer "(?<!\\S)#.*" (str string quoted) word)
     :slash (lexer "//.*|/\\*.*?(?:\\*/|$)" (str string quoted) word)
     :dash (lexer "--.*" (str string quoted) word)
     :lisp (lexer ";.*" string ":?[\\p{L}*!?<>=+_-][\\w*!?<>=+./'-]*")}))

(defn language
  "The language of a path or of the name in a code fence, or nil."
  [name]
  (families (peek (str/split (str/lower-case (str name)) #"[./]"))))

(defn- kind [family ^String text end [_ comment string number word]]
  (cond
    comment :comment
    string :string
    number :number
    (and (= :lisp family) (str/starts-with? word ":")) :number
    (contains? keywords word) :keyword
    (and (not= :lisp family) (< end (.length text)) (= \( (.charAt text end))) :call))

(defn line
  "The text of one line with styles. The text itself does not change."
  ^AttributedString [theme language ^String text]
  (if-let [lexer (when theme (lexers language))]
    (let [matcher (re-matcher lexer text)
          out (AttributedStringBuilder.)]
      (loop [start 0]
        (if (.find matcher)
          (do (.append out (subs text start (.start matcher)))
              (.append out (.group matcher) (theme/style theme (kind language text (.end matcher) (re-groups matcher))))
              (recur (.end matcher)))
          (.append out (subs text start))))
      (.toAttributedString out))
    (AttributedString. text)))
