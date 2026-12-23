(ns parensail.commands-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.commands :as commands]))

(deftest overview-and-menu-cover-the-same-commands
  (doseq [direct? [true false]]
    (let [overview (commands/help direct? nil)
          menu (commands/completions direct? "/" {})]
      (is (<= (count (str/split-lines overview)) 8))
      (is (= (set (map first menu)) (set (re-seq #"/\w+" overview))))
      (is (every? (complement str/blank?) (map second menu))))))

(deftest completion-matches-prefixes-but-help-matches-exact-names
  (let [choices (into {} (commands/completions false "/model" {}))
        detail (commands/help false "model")]
    (is (= #{"/model" "/models"} (set (keys choices))))
    (is (every? (complement str/blank?) (vals choices)))
    (is (= detail (commands/help false "/model")))
    (is (str/includes? detail "/model [ID]"))
    (is (str/includes? detail (choices "/model")))
    (is (not (str/includes? detail "/models")))
    (is (re-find #"(?i)unknown" (commands/help false "mod")))))

(deftest direct-repl-excludes-chat-commands-and-arguments
  (is (seq (commands/completions true "/sta" {})))
  (is (re-find #"(?i)unknown" (commands/help true "model")))
  (doseq [prefix ["/mod" "/model " "/resume "]]
    (is (empty? (commands/completions true prefix {})))))

(deftest exit-shortcuts-are-commands-not-prompts
  (doseq [input ["exit" "quit" "/exit" "/quit"]]
    (is (= ["/exit"] (commands/parse input))))
  (is (= [nil "exit code"] (commands/parse "exit code"))))
