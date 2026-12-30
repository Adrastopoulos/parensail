(ns parensail.manual-test
  "The manual is the same in the program and in a chat, and names only what exists."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.commands.session.help :as help]
            [parensail.main :as main]
            [parensail.manual :as manual]
            [parensail.options :as options]))

(def ^:private registry (commands/registry builtins/all false))

(deftest each-page-is-the-same-on-the-command-line-and-in-a-chat
  (is (= (set manual/topics) (set (map #(str/replace (.getName %) ".md" "") (rest (file-seq (io/file "src/parensail/help")))))))
  (doseq [topic (conj manual/topics "options")
          :let [page (or (manual/page topic) (options/page))]]
    (testing topic
      (is (re-find #"\A# .+\n\n[^\n]+\n\n" page) "a title and a line about it")
      (is (= (str page "\n") (with-out-str (is (= 0 (main/start "help" topic))))))
      (when (manual/page topic) (is (str/starts-with? ((:run help/command) {:registry registry} topic) page))))))

(deftest the-manual-and-the-readme-name-only-options-and-commands-that-exist
  (let [page (str (options/page) (str/join (map :args (vals registry))))]
    (doseq [[name text] (conj (map (juxt identity manual/page) manual/topics) ["README" (slurp "README.md")])
            :let [text (str/replace text #"\]\([^)]*\)" "")]]
      (testing name
        ;; gh and the servers in examples have options of their own.
        (doseq [option (remove #{"--repo" "--stdio"} (re-seq #"--[a-z]+(?:-[a-z]+)*" text))]
          (is (or (str/includes? page option) (str/includes? page (str/replace option #"^--(no-)?" "--[no-]"))) option))
        (doseq [[_ command] (re-seq #"`parensail ([a-z]+)" text)]
          (is (some #(= command (:name %)) options/commands) command))
        (doseq [[_ command] (re-seq #"`/([a-z]+(?:-[a-z]+)*)(?=[ `])" text)]
          (is (contains? registry command) command))
        (doseq [[_ function] (re-seq #"`\(([a-z]+(?:-[a-z]+)*)(?=[ )])" text)]
          (is (not (contains? registry function)) (str function " is a command, so the page says /" function)))))))

(deftest a-page-that-does-not-exist-is-an-error-with-the-way-to-the-list
  (let [said (java.io.StringWriter.)]
    (binding [*err* said] (is (= 1 (main/start "help" "nothing"))))
    (is (str/includes? (str said) "parensail help"))))
