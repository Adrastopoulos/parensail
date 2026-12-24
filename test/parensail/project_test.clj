(ns parensail.project-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.project :as project])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest literal-search-in-checkouts-and-exports-respects-ignore-rules-and-workspace-boundaries
  (let [root (.toFile (Files/createTempDirectory "grep" (make-array FileAttribute 0)))
        dir (doto (io/file root "workspace") .mkdir)
        name "source files/:one [path].txt"
        needle "-.*[a]β"
        link (io/file dir "link")]
    (try
      (io/make-parents dir name)
      (spit (io/file dir name) (str "first\r\n雪 " needle "!\r\n"))
      (spit (io/file root "outside") needle)
      (spit (io/file dir ".gitignore") "ignored\n")
      (spit (io/file dir "ignored") needle)
      (spit (io/file dir "binary") (str "\u0000" needle))
      (spit (io/file dir "long") (str (.repeat "a" 300000) "last needle"))
      (Files/createSymbolicLink (.toPath link) (.toPath (io/file root "outside")) (make-array FileAttribute 0))
      (doseq [git? [false true]]
        (when git? (is (zero? (:exit (sh "git" "init" "--quiet" :dir dir)))))
        (let [result (project/search dir needle)]
          (is (= {:matches [{:path name :line 2 :column 5 :excerpt (str "雪 " needle "!")}]
                  :truncated? false} result))
          (is (= result (project/search dir needle name))))
        (is (= {:matches [] :truncated? false} (project/search dir "no match")))
        (let [row (first (:matches (project/search dir "last needle" "long")))]
          (is (= 300001 (:column row)))
          (is (str/ends-with? (:excerpt row) "last needle"))))
      (doseq [path ["../outside" ".git/config" "a/../../b" (str (.getCanonicalPath dir) "/long")]]
        (is (thrown? clojure.lang.ExceptionInfo (project/search dir needle path))))
      (doseq [bad ["" "a\nb" "\u0000" nil 4]]
        (is (thrown? clojure.lang.ExceptionInfo (project/search dir bad))))
      (finally (io/delete-file link true) (run! io/delete-file (reverse (file-seq root)))))))

(deftest source-exports-complete-real-files-without-following-directory-links
  (let [root (.toFile (Files/createTempDirectory "source" (make-array FileAttribute 0)))
        dir (doto (io/file root "workspace") .mkdir)
        linked (io/file dir "outside")]
    (try
      (doseq [file ["src/one file.clj" "src/日本語.txt" "target/tmp.class" "node_modules/demo/index.js" ".cache/t"]]
        (io/make-parents dir file)
        (spit (io/file dir file) ""))
      (spit (io/file root "private") "")
      (Files/createSymbolicLink (.toPath linked) (.toPath root) (make-array FileAttribute 0))
      (is (= #{"src/one file.clj" "src/日本語.txt"} (set (project/candidates dir))))
      (is (thrown? clojure.lang.ExceptionInfo (project/diff dir nil)))
      (finally (io/delete-file linked true) (run! io/delete-file (reverse (file-seq root)))))))

(deftest file-completion-and-diff-find-whole-paths-beyond-a-command-output-window
  (let [root (.toFile (Files/createTempDirectory "many" (make-array FileAttribute 0)))
        folder (doto (io/file root (.repeat "a" 219)) .mkdir)
        paths (mapv #(str (.getName folder) "/" (format "%04d-東京" %)) (range 1150))]
    (try
      (is (zero? (:exit (sh "git" "init" "--quiet" :dir root))))
      (doseq [path paths] (spit (io/file root path) ""))
      (is (= paths (project/candidates root)))
      (is (= paths (:untracked (project/diff root nil))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest completion-and-diffs-in-a-project-with-no-commit-respect-ignore-and-literal-paths
  (let [root (.toFile (Files/createTempDirectory "fresh" (make-array FileAttribute 0)))
        path "name [1].clj"]
    (try
      (is (zero? (:exit (sh "git" "init" "--quiet" :dir root))))
      (spit (io/file root path) "(ns first)\n")
      (spit (io/file root "name 1.clj") "(ns second)\n")
      (spit (io/file root ".gitignore") "ignored.clj\n")
      (spit (io/file root "ignored.clj") "ignored contents")
      (is (= #{path "name 1.clj" ".gitignore"} (set (project/candidates root))))
      (let [overview (project/diff root nil)
            single (project/diff root path)]
        (is (= #{path "name 1.clj" ".gitignore"} (set (:untracked overview))))
        (is (str/includes? (:patch single) "+(ns first)"))
        (is (not (str/includes? (:patch single) "(ns second)")))
        (is (not (str/includes? (:patch (project/diff root "ignored.clj")) "ignored contents"))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
