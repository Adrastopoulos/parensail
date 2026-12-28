(ns parensail.commands-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.mention :as mention]
            [parensail.sessions :as sessions]))

(def ^:private chat (commands/registry builtins/all false))
(def ^:private direct (commands/registry builtins/all true))

(deftest overview-and-menu-cover-the-same-commands
  (doseq [registry [direct chat]]
    (let [overview (commands/help registry nil)
          menu (commands/completions registry "/" {})]
      (is (<= (count (str/split-lines overview)) 8))
      (is (= (set (map first menu)) (set (re-seq #"/\w+" overview))))
      (is (every? (complement str/blank?) (map second menu))))))

(deftest completion-matches-prefixes-but-help-matches-exact-names
  (let [choices (into {} (map (juxt first second)) (commands/completions chat "/model" {}))
        detail (commands/help chat "model")]
    (is (= #{"/model" "/models"} (set (keys choices))))
    (is (every? (complement str/blank?) (vals choices)))
    (is (= detail (commands/help chat "/model")))
    (is (str/includes? detail "/model [ID]"))
    (is (str/includes? detail (choices "/model")))
    (is (not (str/includes? detail "/models")))
    (is (re-find #"(?i)unknown" (commands/help chat "mod")))))

(deftest direct-repl-excludes-chat-commands-and-arguments
  (is (seq (commands/completions direct "/sta" {})))
  (is (re-find #"(?i)unknown" (commands/help direct "model")))
  (doseq [prefix ["/mod" "/model " "/resume "]]
    (is (empty? (commands/completions direct prefix {})))))

(deftest exit-shortcuts-are-commands-not-prompts
  (doseq [input ["exit" "quit" "/exit" "/quit"]]
    (is (= ["/exit"] (commands/parse input))))
  (is (= [nil "exit code"] (commands/parse "exit code"))))

(deftest only-an-opening-parenthesis-at-the-start-is-code
  (is (= ["/repl" "(+ 1 2)"] (commands/parse "  (+ 1 2) ")))
  (doseq [input ["fix it (now)" "[1 2]" "'(1 2)"]]
    (is (= [nil input] (commands/parse input)))))

(deftest resume-filters-the-entire-workspace-catalog
  (let [older {:id "abcdef01-1234-5678-9012-345678901234" :updated-at 1000
               :title "Fix Invoice Rounding [v2].*" :interrupted? true}
        newer (assoc older :id "abcdef01-9999-5678-9012-345678901234"
                     :title "Invoice rounding follow-up" :interrupted? false)
        items (concat (for [n (range 25)]
                        {:id (format "%08d-1234-5678-9012-345678901234" n)
                         :updated-at 3000 :title "Something else"})
                      [newer older])
        options {:recent (constantly items)}
        matches #(commands/completions chat (str "/resume " %) options)]
    (is (= 27 (count (matches ""))))
    (is (= (map :id [newer older]) (map first (matches "  INVOICE rounding  "))))
    (is (= (map :id [newer older]) (map first (matches "ABcdEF01"))))
    (is (= [(:id older)] (map first (matches "ABCDEF01-12"))))
    (is (= [(:id older)] (map first (matches "[v2].*"))))
    (is (empty? (matches "invoice.*rounding")))
    (is (empty? (matches "bcdef01")))
    (is (= (sessions/listing [older]) (str "abcdef01  " (second (first (matches "[v2]"))))))
    (is (str/includes? (second (last (matches "invoice"))) "[interrupted] Fix Invoice Rounding"))
    (is (not (str/includes? (second (first (matches "invoice"))) "[interrupted]")))
    (is (empty? (commands/completions direct "/resume invoice" options)))
    (is (empty? (commands/completions chat "/resume invoice" {:recent (constantly nil)})))
    (is (empty? (commands/completions chat "/resume invoice" {})))))

(deftest trailing-file-mentions
  (is (= {:start 0 :query "src"} (mention/active "@src")))
  (is (= {:start 3 :query "src/a b"} (mention/active "🔎\n@\"src/a b")))
  (let [path "a \"quote\" and \\backslash"]
    (is (= {:start 0 :query path} (mention/active (str "@" (apply str (butlast (pr-str path))))))))
  (doseq [line ["x@y" "hello a@b.com" "/resume @src" "  /resume @src" "@a now" "@a " "@\"a b\"" "@\"a b\" next"]]
    (is (nil? (mention/active line)))))

(deftest file-ranking-precedes-the-menu-limit
  (let [paths (concat (for [i (range 150)] (str i "/a[1]x")) ["[1]/readme" "dir/[1]" "[1]"])
        options (commands/completions chat "read @[1]" {:files (constantly paths)})]
    (is (= 100 (count options)))
    (is (= ["@[1]" "@dir/[1]" "@[1]/readme"] (mapv first (take 3 options))))))
