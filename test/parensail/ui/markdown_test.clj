(ns parensail.ui.markdown-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.markdown :as markdown]
            [parensail.ui.theme :as theme])
  (:import [org.jline.utils AttributedString]))

(def ^:private color (theme/theme nil))

(defn- lines [& text]
  (str/join "\n" text))

(defn- unstyled [text]
  (str/replace text #"\033\[[0-9;]+m" ""))

(defn- columns [text]
  (.columnLength (AttributedString. ^String text)))

(def ^:private commands
  (lines "| Command | Behavior |"
         "|---|---|"
         "| `(stop)` or Ctrl+C while active | Interrupt the current turn, clear queued messages, and stay in the session. |"
         "| `(exit)` | Cancel outstanding work, close the session and REPL, and return to your shell. |"))

(def ^:private rich
  (lines "Session recovery" "---" ""
         "The **checkpoint** is written *before* the `result`, so ~~retry~~ see [history](src/parensail/session/history.clj#L94)."
         "Next line 100% <b>done</b> 这是一个很长的句子，包含标点。 👩‍💻👩‍💻👩‍💻" ""
         "9. first" "" "   with `code`" "" "10. second" "    - nested item that is long enough to wrap somewhere" "      - deeper" ""
         "> quoted" "> - in a list" ""
         "```clojure" "(defn save! [{:keys [store id]} messages]" "" "    (spit (io/file store id) (pr-str messages)))" "```" ""
         commands "" "***" "" "    indented" "" "Done."))

(deftest model-text-cannot-send-terminal-controls
  (let [attack "\033[31mred &#27;[2J \033]8;;http://evil\007x\033]8;;\007 \u009b1m &#x202e;live\u2066 \u200b"
        text (lines attack "" (str "`" attack "`") "" (str "[" attack "](http://a/\u202e\u009b2J)") ""
                    "| a |" "|---|" (str "| " attack " |") "" (str "<p>" attack) "</p>" ""
                    (str "```clj " attack) attack "```")
        safe? #(not (re-find #"[\p{Cc}&&[^\n]]|[\u200b\u202a-\u202e\u2066-\u2069]" %))]
    (is (safe? (markdown/render text 60 false)))
    (is (safe? (unstyled (markdown/render text 60 color))))
    (is (= "�[31mred �[2J" (markdown/render "\033[31mred &#27;[2J" 60 color)))))

(deftest html-and-percent-signs-stay-literal
  (is (= "100%s <b onclick=\"x\">hi</b> %{x%}"
         (markdown/render "100%s <b onclick=\"x\">hi</b> %{x%}" 60 color)))
  (is (= "<div>\n  a\n</div>" (markdown/render "<div>\n  a\n</div>" 60 color))))

(deftest every-line-fits-and-no-text-is-lost-at-any-width
  (let [text (str/replace rich commands "")
        ink #(str/replace % #"[\s↳│─]" "")
        whole (ink (markdown/render text 500 false))]
    (doseq [width (range 2 100)]
      (is (>= width (apply max (map columns (str/split-lines (markdown/render rich width false))))) (str width))
      (is (= whole (ink (markdown/render text width false))) (str width)))))

(deftest color-changes-styles-but-not-text-and-each-line-resets-itself
  (let [out (markdown/render rich 40 color)
        plain (markdown/render rich 40 false)]
    (is (not (str/includes? plain "\033")))
    (is (= (str/replace plain #"[`#~ ]" "") (str/replace (unstyled out) #"[`#~ ]" "")))
    (doseq [line (str/split-lines out)]
      (is (not (str/includes? (str/replace line #"\033\[[0-9;]+m[^\033]+\033\[0m" "") "\033"))))
    (is (str/includes? (markdown/render "a **b *c***" 40 color) "\033[1mb \033[0m\033[3;1mc\033[0m"))))

(deftest tables-align-when-they-fit-and-become-records-when-they-do-not
  (is (= (lines "Command                          Behavior"
                "────────────────────────────────────────────────────────────────────────────────"
                "`(stop)` or Ctrl+C while active  Interrupt the current turn, clear queued"
                "                                 messages, and stay in the session."
                "`(exit)`                         Cancel outstanding work, close the session and"
                "                                 REPL, and return to your shell.")
         (markdown/render commands 80 false)))
  (is (= (lines "Command / Behavior"
                ""
                "`(stop)` or Ctrl+C while active"
                "  Interrupt the current turn, clear"
                "  queued messages, and stay in the"
                "  session."
                ""
                "`(exit)`"
                "  Cancel outstanding work, close the"
                "  session and REPL, and return to your"
                "  shell.")
         (markdown/render commands 40 false)))
  (is (= (lines "名前    n" "─────────" "日本    1" "👩‍💻    100")
         (markdown/render "| 名前 | n |\n|---|--:|\n| 日本 | 1 |\n| 👩‍💻 | 100 |" 40 false))))

(deftest table-cells-keep-text-after-an-unescaped-pipe
  (let [out (markdown/render "| a | b |\n|---|---|\n| 1 | `ps | grep x` |\n| 2 || three |\n| 4 |" 60 false)]
    (is (str/includes? out "`ps | grep x`"))
    (is (str/includes? out "three"))
    (is (= "4" (last (str/split-lines out))))))

(deftest code-keeps-its-characters-and-marks-wrapped-lines
  (is (= (lines "  ├── src" "  │   └── a_b_c.clj" "" "      x   y")
         (markdown/render "```\n├── src\n│   └── a_b_c.clj\n\n\tx\ty\n```" 40 color)))
  (is (= (lines "sh" "    clojure -M:test" "↳   --namespace a.b")
         (markdown/render "```sh\n  clojure -M:test --namespace a.b\n```" 22 false)))
  (is (= (lines "  \033[31m-old\033[0m" "  \033[32m+new\033[0m" "   same")
         (str/replace-first (markdown/render "```diff\n-old\n+new\n same\n```" 40 color) #".*\n" ""))))

(deftest list-numbers-line-up-and-keep-their-start
  (is (= (lines " 9. nine" "10. ten" "    ◦ nested") (markdown/render "9. nine\n10. ten\n    - nested" 40 false)))
  (is (= (lines "• a" "" "• b") (markdown/render "- a\n\n- b" 40 false))))

(deftest hostile-nesting-is-shown-instead-of-overflowing-the-stack
  (doseq [marker [">" "- " "*a " "[" "**a "]]
    (is (str/includes? (markdown/render (str (str/join (repeat 20000 marker)) "deep") 80 color) "deep"))))

(deftest committing-text-before-the-boundary-renders-like-the-whole-message
  (let [text (str rich "\n\n# Next\ntext\n\n- a\n\n  b\n\n\n- c\n\n~~~\nopen\n\n~~~\nlast\n\n1. x\n\n2. y\n")
        [chunks tail] (reduce (fn [[chunks tail] c]
                                (let [tail (str tail c) cut (markdown/boundary tail)]
                                  (if (pos? cut) [(conj chunks (subs tail 0 cut)) (subs tail cut)] [chunks tail])))
                              [[] ""] text)]
    (is (< 10 (count chunks)))
    (is (= text (str (str/join chunks) tail)))
    (is (= (markdown/render text 60 color)
           (str/join "\n\n" (map #(markdown/render % 60 color) (conj chunks tail)))))))

(deftest preview-leaves-complete-replies-alone
  (doseq [source [nil "" " \r\n"]]
    (is (= {:source "" :truncated? false} (markdown/preview source))))
  (doseq [source [rich (str (apply str (repeat 1198 "界")) "🔎")]]
    (is (= {:source source :truncated? false} (markdown/preview source)))))

(deftest preview-never-splits-a-closing-fence
  (let [prefix "Summary.\n\n```\n"
        text (str prefix (apply str (repeat (- 1198 (count prefix)) "a")) "\n```\n\nNext.")]
    (is (= \` (nth text 1199)))
    (is (= {:source "Summary." :truncated? true} (markdown/preview text)))))

(deftest preview-keeps-only-complete-top-level-blocks
  (let [long-line (apply str (repeat 3000 "界"))
        intro "**Done** 👩‍💻 &#27;[2J"]
    (doseq [block [(str "```clj\nfirst\n\n" long-line "\n```")
                   (str "~~~~\r\ntext\r\n\r\n" long-line "\r\n~~~~")
                   (lines "- item" "" (str "  " long-line))
                   (lines "| cost |" "|---|" "| 1 |" (str "|" long-line "|"))
                   (str (apply str (repeat 2399 "x")) "🔎" long-line)
                   (str (apply str (repeat 1199 "x")) "🔎" long-line)]]
      (is (= {:source "" :truncated? true} (markdown/preview block)))
      (is (= {:source intro :truncated? true} (markdown/preview (str intro "\r\n\r\n" block)))))
    (let [complete (lines intro "" "```clj" "(inc 1)" "```")
          {:keys [source truncated?]} (markdown/preview (lines complete "" long-line))]
      (is truncated?)
      (is (= complete source))
      (doseq [theme [color nil]]
        (is (= "Done 👩‍💻 �[2J\n\nclj\n  (inc 1)" (unstyled (markdown/render source 60 theme))))))))

(deftest unfinished-markdown-stays-readable
  (is (= "**bold unfin" (markdown/render "**bold unfin" 40 color)))
  (is (= "  (defn" (markdown/render "```\n(defn" 40 color)))
  (is (= "" (markdown/render "" 40 color))))
