(ns parensail.ui.block-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.block :as block]
            [parensail.ui.highlight :as highlight]
            [parensail.ui.theme :as theme]
            [parensail.ui.views :as views])
  (:import [org.fife.ui.rsyntaxtextarea TokenMakerFactory]
           [org.jline.utils AttributedString]))

(def ^:private themes [nil (theme/theme nil) (theme/theme {:fg 0xabb2bf :bg 0x282c34}) (theme/theme {:fg 0x222222 :bg 0xffffff})])

(def ^:private change
  {:path "src/界/price.py" :added 5 :removed 1
   :hunks [{:line 98 :before ["\treturn int(cents)\033[2J"] :after ["    return cents // 100  # 界界界界" "b" "c" "d" "e"]}]})

(deftest every-row-of-every-block-fits-and-carries-no-terminal-control
  (doseq [theme themes
          width [3 8 20 41 80 200]
          [kind body] [[:user "Fix 界界界 it\n\n  now"] [:reply "Some **bold** text\n\n> quote\n\n| a | b |\n|---|---|\n| 1 | 2 |"]
                       [:step {:mark :bad :title (.repeat "long title " 30) :detail "Assertion\nError" :note "exit 1  2.5s"}]
                       [:step {:mark :good :title "t" :detail (.repeat "界" 200)}]
                       [:change change] [:change (assoc change :bare? true)]
                       [:failure {:command "make test" :exit 2 :lines ["a\033[2J" "b"]}]
                       [:note "Resumed"] [:summary "17s · 2 steps"]]
          ^AttributedString row (block/rows kind body width theme)]
    (is (<= (.columnLength row) width) (pr-str kind width (str row)))
    (is (not (re-find #"[\p{Cc}]" (str row))) (pr-str kind width))))

(deftest prose-uses-the-full-width-of-a-wide-terminal
  (doseq [kind [:user :reply]
          :let [rows (block/rows kind (str/join " " (repeat 100 "word")) 160 nil)]]
    (is (< 150 (.columnLength ^AttributedString (first rows)) 161) (pr-str kind))))

(deftest a-change-shows-its-lines-with-numbers-and-says-how-many-are-hidden
  (is (= ["    src/界/price.py:98  +5 −1"
          "      98 −   return int(cents)�[2J"
          "      98 +     return cents // 100  # 界界界界"
          "      99 + b"
          "     100 + c"
          "    … 2 more lines"]
         (mapv (comp str/trimr str) (block/rows :change (assoc change :line 98) 80 nil)))))

(deftest a-step-names-the-cause-of-a-failure-and-never-marks-one-as-done
  (doseq [[cell expected] [[{:title "Run" :result "…" :failed {:cause "def discount(x):\n  ...\nAssertionError\n" :exit 1}}
                            {:mark :bad :title "Run" :detail nil :note "exit 1" :lines ["def discount(x):" "  ..." "AssertionError"]}]
                           [{:title "Run" :result "…" :failed {:cause "Not found" :exit 4}}
                            {:mark :bad :title "Run" :detail nil :note "exit 4" :lines ["Not found"]}]
                           [{:title "Check" :result "Still running as ab12." :failed false :running "ab12" :note "9.0s"}
                            {:mark :running :title "Check" :detail "goes on · (jobs \"ab12\")" :note "9.0s"}]
                           [{:title "Run" :result "…" :failed {:cause "Divide by zero"} :note "1.2s"}
                            {:mark :bad :title "Run" :detail "Divide by zero" :note "1.2s"}]
                           [{:title "Read a log" :result "Error: Command exited 1: an old line\nnil" :failed false :note "1.2s"}
                            {:mark :good :title "Read a log" :detail "→ Error: Command exited 1: an old line" :note "1.2s"}]
                           [{:title "Saved before failures were" :result "Error: it could have failed"}
                            {:mark :open :title "Saved before failures were" :detail "→ Error: it could have failed" :note ""}]
                           [{:title "Run" :result "Interrupted" :stopped? true}
                            {:mark :stopped :title "Run" :detail "Interrupted" :note ""}]
                           [{:title "Edit" :result "nil" :failed false :change {:path "a.py" :line 2 :added 1 :removed 1}}
                            {:mark :good :title "Edit" :detail "a.py:2" :note "+1 −1"}]
                           [{:title "Name" :result "\"rate.py\"" :failed false} {:mark :good :title "Name" :detail "→ rate.py" :note ""}]
                           [{:title "Data" :result "{:exit 0, :out \"\"}\nnil" :failed false} {:mark :good :title "Data" :detail nil :note ""}]
                           [{:title "List" :result "\"a\\nb\"" :failed false} {:mark :good :title "List" :detail nil :note ""}]
                           [{:title "Count" :result "42" :failed false} {:mark :good :title "Count" :detail "→ 42" :note ""}]
                           [{:title "Read" :result (.repeat "x" 500) :failed false} {:mark :good :title "Read" :detail nil :note ""}]
                           [{:code "(inc 1)" :result "2" :failed false} {:mark :good :title "clj (inc 1)" :detail "→ 2" :note ""}]]]
    (is (= expected (views/step cell)))))

(deftest highlighting-never-changes-the-code
  (doseq [language (cons nil (.keySet (TokenMakerFactory/getDefaultInstance)))
          :let [code ["" "return \"unclosed" "x = 'it''s' # note 1.5e3" "(defn f [{:keys [a]}] ;; why" "a // b /* c" "-- 界 \\\" `x"
                      "<a b='c'>界</a> */ \"\"\" ''' -->" "é😀 = %{x} #{y} ${z} 0x1F .5 5. �[2J"]]
          start (range (count code))
          :let [code (drop start code)]]
    (is (= code (map str (highlight/lines (theme/theme nil) language code))) (pr-str language start))))

(deftest a-path-or-the-name-of-a-fence-tells-the-language
  (doseq [[language names] {"text/python" ["a.py" "src/x.y/A.PY" "py" "python"]
                            "text/clojure" ["core.clj" "app.cljs" "deps.edn" "clojure" "Clojure"]
                            "text/typescript" ["a.ts" "a.tsx" "ts" "typescript"] "text/unix" ["run.sh" "sh" "bash" "zsh" "shell"]
                            "text/dockerfile" ["Dockerfile" "dockerfile"] "text/makefile" ["Makefile" "makefile"]
                            nil [nil "" "/" "." "README" "a.unknown" "text" "plain" "notes.txt"]}
          name names]
    (is (= language (highlight/language name)) (pr-str name))))

(deftest a-comment-keeps-its-color-over-several-lines
  (let [theme (theme/theme nil)
        inks (fn [language & code]
               (for [^AttributedString row (highlight/lines theme language code)] (.styleAt row (dec (.length row)))))]
    (is (= [:comment :comment :keyword] (map {(:comment theme) :comment (:keyword theme) :keyword} (inks "text/java" "/* a" "return" "*/ return"))))
    (is (= [:string :string] (map {(:string theme) :string} (inks "text/python" "x = \"\"\"a" "return"))))))

(deftest colors-of-the-terminal-give-shades-and-their-absence-gives-none
  (let [ground #(second (re-find #"\033\[[0-9;]*48;2;(\d+;\d+;\d+)" (theme/ansi (first (block/rows :user "hi" 20 %)))))]
    (is (= "50;55;63" (ground (nth themes 2))))
    (is (some? (ground (nth themes 3))))
    (is (nil? (ground (nth themes 1))))
    (is (= ["▌ hi"] (map str (block/rows :user "hi" 20 nil))))))

(deftest a-palette-color-replaces-the-shade-below-it
  (let [quoted (str/join (map theme/ansi (block/rows :reply "> see `code` there" 40 (nth themes 2))))]
    (is (re-find #"\033\[36mcode\033\[0m" quoted))
    (is (re-find #"\033\[38;2;\d+;\d+;\d+m there" quoted))))

(deftest a-long-line-of-output-goes-on-below-its-start-and-loses-nothing
  (is (= ["  →  abcdefg" "  hijklmnopq" "  rs" "  next"]
         (map str (block/rows :styled "  →  abcdefghijklmnopqrs\n  next" 12 nil)))))
