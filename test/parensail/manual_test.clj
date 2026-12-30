(ns parensail.manual-test
  "The manual is the same in the program, in a chat and on the site, and names only what exists."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.commands.session.help :as help]
            [parensail.main :as main]
            [parensail.manual :as manual]
            [parensail.options :as options])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(load-file "site/pages.clj")

(def ^:private registry (commands/registry builtins/all false))

(defn- words
  "The words that a reader sees, without the marks of Markdown and HTML."
  [text]
  (re-seq #"[\p{L}\p{N}]+" text))

(defn- read-page [markdown]
  (words (-> markdown (str/replace #"(?m)^```\w*$" "") (str/replace #"\]\([^)]*\)" ""))))

(defn- read-html [html]
  (words (reduce (fn [text [from to]] (str/replace text from to))
                 (str/replace (second (re-find #"(?s)<main>(.*)</main>" html)) #"<[^>]*>" " ")
                 {"&lt;" "<" "&gt;" ">" "&quot;" "\"" "&amp;" "&"})))

(deftest each-page-is-the-same-on-the-command-line-in-a-chat-and-on-the-site
  (is (= (set manual/topics) (set (map #(str/replace (.getName %) ".md" "") (rest (file-seq (io/file "src/parensail/help")))))))
  (let [site (.toFile (Files/createTempDirectory "site" (make-array FileAttribute 0)))]
    (try
      ((resolve 'pages/build!) site)
      (is (.isFile (io/file site "install")))
      (doseq [topic (conj manual/topics "options")
              :let [page (or (manual/page topic) (options/page))]]
        (testing topic
          (is (re-find #"\A# .+\n\n[^\n]+\.\n\n" page) "a title and a line about it")
          (is (= (str page "\n") (with-out-str (is (= 0 (main/start "help" topic))))))
          (when (manual/page topic) (is (str/starts-with? ((:run help/command) {:registry registry} topic) page)))
          (is (= (read-page page) (read-html (slurp (io/file site "help" (str topic ".html"))))))
          (is (str/includes? (slurp (io/file site "help" "index.html")) (str topic ".html")))))
      (finally (run! io/delete-file (reverse (file-seq site)))))))

(deftest the-manual-and-the-readme-name-only-options-commands-and-functions-that-exist
  (let [page (options/page)]
    (doseq [[name text] (conj (map (juxt identity manual/page) manual/topics) ["README" (slurp "README.md")])
            :let [text (str/replace text #"\]\([^)]*\)" "")]]
      (testing name
        ;; gh and the servers in examples have options of their own.
        (doseq [option (remove #{"--repo" "--stdio"} (re-seq #"--[a-z]+(?:-[a-z]+)*" text))]
          (is (or (str/includes? page option) (str/includes? page (str/replace option #"^--(no-)?" "--[no-]"))) option))
        (doseq [[_ command] (re-seq #"`parensail ([a-z]+)" text)]
          (is (some #(= command (:name %)) options/commands) command))
        ;; (mcp …) is a function that a hook gets.
        (doseq [[_ function] (remove #(= "mcp" (second %)) (re-seq #"`\(([a-z]+(?:-[a-z]+)*)(?=[ )])" text))]
          (is (contains? registry function) function))))))

(deftest a-page-that-does-not-exist-is-an-error-with-the-way-to-the-list
  (let [said (java.io.StringWriter.)]
    (binding [*err* said] (is (= 1 (main/start "help" "nothing"))))
    (is (str/includes? (str said) "parensail help"))))
