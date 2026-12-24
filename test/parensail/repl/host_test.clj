(ns parensail.repl.host-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest the-workspace-cannot-include-the-whole-user-account
  (is (thrown-with-msg? Exception #"home directory" (repl/start (System/getProperty "user.home") {}))))

(deftest workspace-cells-retain-definitions-after-errors-but-cannot-read-parent-or-change-git
  (let [root (.toFile (Files/createTempDirectory "parensail" (make-array FileAttribute 0)))
        workspace (io/file root "project")
        git (io/file workspace ".git")
        outside (io/file root "private")]
    (try
      (.mkdirs git)
      (spit outside "off limits")
      (with-open [worker (repl/start workspace {})]
        (let [cell #(repl/evaluate worker %)]
          (cell "(def x 40)\n(spit \"answer\" (str (+ x 2)))")
          (is (= "42" (slurp (io/file workspace "answer"))))
          (is (str/starts-with? (cell "(+ x") "Error:"))
          (is (= "42" (cell "(+ x 2)")))
          (is (= "\"42\"" (cell "(:out (sh \"cat\" \"answer\"))")))
          (is (= "nil" (cell "(System/getenv \"PARENSAIL_API_KEY\")")))
          (is (= "0" (cell "(:exit (sh \"git\" \"--version\"))")))
          (is (str/starts-with? (cell "(slurp \"../private\")") "Error:"))
          (is (str/starts-with? (cell "(spit \".git/config\" \"no\")") "Error:"))
          (is (not (.exists (io/file git "config"))))
          (is (str/ends-with? (cell "(apply str (repeat 20000 \\x))") "[output truncated]"))))
      (finally
        (doseq [f (reverse (file-seq root))] (io/delete-file f))))))

(deftest closing-a-worker-cleans-private-scratch-even-after-the-worktree-disappears
  (let [dir (.toFile (Files/createTempDirectory "detached" (make-array FileAttribute 0)))
        worker (repl/start dir {})
        private-dir (io/file (:scratch worker))]
    (try
      (with-open [w worker]
        (is (= "nil" (repl/evaluate w "(spit (io/file (System/getProperty \"java.io.tmpdir\") \"review\") \"private\")")))
        (is (= "private" (slurp (io/file private-dir "review"))))
        (io/delete-file dir))
      (is (not (.exists private-dir)))
      (finally (io/delete-file dir true)))))

(deftest a-reviewer-can-inspect-the-workspace-but-cannot-edit-it
  (let [root (.toFile (Files/createTempDirectory "review" (make-array FileAttribute 0)))
        file (io/file root "input")]
    (try
      (spit file "original")
      (with-open [worker (repl/start root {:read-only? true})]
        (is (str/starts-with? (repl/evaluate worker "(spit \"input\" \"changed\")") "Error:"))
        (is (= "\"original\"" (repl/evaluate worker "(slurp \"input\")"))))
      (finally (io/delete-file file) (io/delete-file root)))))
