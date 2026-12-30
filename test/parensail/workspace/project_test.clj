(ns parensail.workspace.project-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.workspace.host :as host]
            [parensail.workspace.project :as project])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest workspace-status-counts-changed-paths-on-unborn-and-detached-heads
  (let [root (.toFile (Files/createTempDirectory "status" (make-array FileAttribute 0)))
        git (fn [& args]
              (let [{:keys [exit out err]} (apply sh "git" "-c" "user.name=Test" "-c" "user.email=test@example.org"
                                                  (concat args [:dir root]))]
                (is (zero? exit) err)
                (str/trim out)))
        old "? old\nname"
        tracked (io/file root "tracked")]
    (try
      (is (nil? (project/status root)))
      (is (nil? (project/revision root)))
      (git "init" "-q" "-b" "topic/status")
      (is (nil? (project/revision root)))
      (is (= {:branch "topic/status" :changed 0} (project/status root)))
      (spit (io/file root ".gitignore") "ignored\n")
      (spit (io/file root "ignored") "skip")
      (spit (io/file root old) "rename me")
      (spit tracked "first")
      (git "add" ".")
      (is (= 3 (:changed (project/status root))))
      (git "commit" "-qm" "initial")
      (git "checkout" "-q" "--detach")
      (is (= (git "rev-parse" "HEAD") (project/revision root)))
      (let [id (subs (git "rev-parse" "HEAD") 0 7)]
        (is (= {:branch id :changed 0} (project/status root)))
        (git "mv" old "new")
        (spit tracked "staged")
        (git "add" "tracked")
        (spit tracked "also unstaged")
        (spit (io/file root ".gitignore") "ignored\nother\n")
        (io/make-parents root "dir/a")
        (doseq [name ["dir/a" "dir/b\n雪"]] (spit (io/file root name) ""))
        (is (= {:branch id :changed 5} (project/status root))))
      (git "config" "filter.example.clean" "false")
      (is (nil? (project/status root)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest streamed-status
  (let [output (atom nil)
        header "# branch.oid (initial)\u0000# branch.head main\u0000"]
    (with-redefs [host/inspect
                  (fn [{:keys [read-stdout]} & args]
                    (let [data (if (some #{"config"} args) "core.bare\u0000" @output)]
                      {:exit 0 :stdout (read-stdout (java.io.ByteArrayInputStream. (.getBytes data "UTF-8")))}))]
      (reset! output (str header "2 R. new\u0000? old\u00001 MM file\u0000u UU conflict\u0000"
                          (.repeat "? untracked\u0000" 100001)))
      (is (= {:branch "main" :changed 100004} (project/status ".")))
      (doseq [partial ["? partial" "2 R. new\u0000"]]
        (reset! output (str header partial))
        (is (nil? (project/status ".")))))))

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

(deftest search-tells-when-it-skips-what-it-cannot-read
  (let [root (.toFile (Files/createTempDirectory "unreadable" (make-array FileAttribute 0)))
        file (io/file root "app.py")
        folder (doto (io/file root "folder") .mkdir)
        hit (fn [path] {:path path :line 1 :column 1 :excerpt "needle"})]
    (try
      (is (zero? (:exit (sh "git" "init" "--quiet" :dir root))))
      ;; Git warns about this pattern, but skips no file.
      (spit (io/file root ".gitattributes") "!pattern text\n")
      (spit file "needle")
      (.setReadable file false)
      (is (= {:matches [] :truncated? true} (project/search root "needle")))
      (.setReadable file true)
      (spit (io/file folder "b.py") "needle")
      (.setReadable folder false)
      (is (= {:matches [(hit "app.py")] :truncated? true} (project/search root "needle")))
      (.setReadable folder true)
      (is (= {:matches [(hit "app.py") (hit "folder/b.py")] :truncated? false} (project/search root "needle")))
      (finally
        (.setReadable folder true)
        (run! io/delete-file (reverse (file-seq root)))))))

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
      (is (= 1150 (:changed (project/status root))))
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
