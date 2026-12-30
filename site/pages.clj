(ns pages
  "Makes parensail.org: the files of this directory, and the manual from the same pages that
  the program shows. clojure -Srepro -M -i site/pages.clj -e '(pages/build! \"target/site\")'"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.manual :as manual]
            [parensail.options :as options])
  (:import [java.io File]
           [org.commonmark.ext.gfm.tables TablesExtension]
           [org.commonmark.parser Parser]
           [org.commonmark.renderer.html HtmlRenderer]))

(def ^:private extensions [(TablesExtension/create)])

(defn- html [markdown]
  (.render (-> (HtmlRenderer/builder) (.extensions extensions) .build)
           (.parse (-> (Parser/builder) (.extensions extensions) .build) markdown)))

(defn- frame [title body]
  (-> (slurp "site/page.html") (str/replace "{{title}}" title) (str/replace "{{body}}" body)))

(defn- title [text] (subs (first (str/split-lines text)) 2))

(defn page
  "One page of the manual as HTML."
  [text]
  (frame (title text) (html text)))

(def ^:private texts
  (concat (map (juxt identity manual/page) manual/topics) [["options" (options/page)]]))

(defn- index []
  (frame "Manual" (html (str "# Manual\n\n" (str/join "\n" (for [[topic text] texts]
                                                          (str "- [" (title text) "](" topic ".html) " (nth (str/split-lines text) 2))))))))

(defn build!
  "Writes the whole site into a directory."
  [dir]
  (doseq [^File file (file-seq (io/file "site")) :when (and (.isFile file) (not (#{"pages.clj" "page.html"} (.getName file))))
          :let [target (io/file dir (str (.relativize (.toPath (io/file "site")) (.toPath file))))]]
    (io/make-parents target)
    (io/copy file target))
  (io/make-parents (io/file dir "help" "index.html"))
  (spit (io/file dir "help" "index.html") (index))
  (doseq [[topic text] texts] (spit (io/file dir "help" (str topic ".html")) (page text))))
