(ns parensail.project-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.project :as project])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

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
