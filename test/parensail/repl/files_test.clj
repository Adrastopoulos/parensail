(ns parensail.repl.files-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-folder-preview-skips-links-hidden-and-private-files-and-bounds-the-read
  (let [root (.toFile (Files/createTempDirectory "view" (make-array FileAttribute 0)))
        src (doto (io/file root "src") .mkdir)
        link (io/file src "link")]
    (try
      (doseq [name [".config" "service.key" "tokens.json" "other.env.local"]] (spit (io/file src name) "private"))
      (spit (io/file root "other") "not requested")
      (Files/createSymbolicLink (.toPath link) (.toPath (io/file root "other")) (make-array FileAttribute 0))
      (spit (io/file src "large") (.repeat "huge" 5000))
      (spit (io/file src "a") "line one\nline two\n")
      (spit (io/file src "b") "more\n")
      (with-open [worker (repl/start root {:read-only? true})]
        (doseq [source ["(file/view \"src\")" "(file/view \"src/a\" \"src/b\")"]]
          (let [result (repl/evaluate worker source)]
            (is (str/includes? result "2: line two"))
            (is (str/includes? result "1: more"))
            (is (not (re-find #"private|not requested|huge|\.config" result)))))
        (is (str/includes? (repl/text (repl/evaluate worker "(file/view \"..\")")) "Error:")))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest an-explicit-overview-shows-related-sources-and-a-bounded-data-sample-without-walking-deeper
  (let [root (.toFile (Files/createTempDirectory "outline" (make-array FileAttribute 0)))
        src (doto (io/file root "src") .mkdir)
        inner (doto (io/file src "nested") .mkdir)
        output (doto (io/file root "build") .mkdir)]
    (try
      (spit (io/file root "items.csv") (str "sku,title\n" (.repeat "a,b\n" 5000) "tail-marker\n"))
      (spit (io/file src "library.py") "def parse(row):\n    return row[1]\n")
      (spit (io/file inner "other.txt") "deep-marker")
      (spit (io/file output "artifact.txt") "build-marker")
      (spit (io/file root "token.txt") "private-marker")
      (with-open [worker (repl/start root {:read-only? true})]
        (let [overview (repl/evaluate worker "(file/view)")]
          (is (str/includes? overview "1: sku,title"))
          (is (str/includes? overview "2:     return row[1]"))
          (is (not (re-find #"tail-marker|private-marker|deep-marker|build-marker" overview)))
          (is (not (str/includes? (repl/evaluate worker "(file/view \".\")") "return row")))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-failed-match-or-invalid-path-leaves-the-whole-batch-untouched
  (let [root (.toFile (Files/createTempDirectory "file-batch" (make-array FileAttribute 0)))
        events (atom [])
        a (io/file root "a") b (io/file root "b")]
    (try
      (spit a "before")
      (spit b "start end")
      (with-open [worker (repl/start root {:event! #(swap! events conj %)})]
        (let [cell #(repl/text (repl/evaluate worker %))]
          (doseq [other ["\"b\" [[\"absent\" \"after\"]]"
                         "\"b\" [[\"start\" \"A\"] [\"art\" \"B\"]]"
                         "\"./a\" [[\"before\" \"other\"]]"
                         "\"../outside\" [[\"old\" \"new\"]]"]]
            (is (str/includes? (cell (str "(file/edit {\"a\" [[\"before\" \"after\"]] " other "})")) "Error:"))
            (is (= ["before" "start end"] (mapv slurp [a b])))
            (is (empty? @events)))
          (is (= "0" (cell (str "(file/edit {\"a\" [[\"before\" \"after\"]] \"b\" [[\"start\" \"end\"] [\"end\" \"start\"]]})"
                                "(:exit (sh \"test $(cat a) = after && grep -q '^end start$' b\"))"))))
          (is (= #{"a" "b"} (set (map :path @events))))
          (is (= ["after" "end start"] (mapv slurp [a b])))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest two-far-apart-changes-remain-reviewable-without-workspace-snapshots
  (let [root (.toFile (Files/createTempDirectory "review" (make-array FileAttribute 0)))
        events (atom []) file (io/file root "item")]
    (try
      (spit file (str "old head\n" (.repeat "unchanged\n" 50) "old tail\n"))
      (with-open [worker (repl/start root {:event! #(swap! events conj %)})]
        (let [call #(repl/text (repl/evaluate worker %))]
          (call "(file/edit \"item\" [[\"old head\" \"new head\"] [\"old tail\" \"new tail\"]])")
          (is (= [1 52] (mapv :line (:hunks (first @events)))))
          (is (= [2 2] ((juxt :added :removed) (first @events))))
          (call "(file/edit \"item\" \"new head\" \"revised head\")")
          (let [patch (call "(print (file/changes \"item\"))")]
            (is (str/includes? patch "-old head"))
            (is (str/includes? patch "+revised head"))
            (is (str/includes? patch "+new tail"))
            (is (not (str/includes? patch "-unchanged"))))
          (is (= ["item"] (vec (.list root))))
          (is (= "true" (call "(and (str/ends-with? (str (io/file \"item\")) \"item\") (not (.startsWith (System/getProperty \"java.io.tmpdir\") (System/getProperty \"user.dir\"))))")))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest exact-replacement-preserves-existing-work-modes-and-reports-real-lines
  (let [root (.toFile (Files/createTempDirectory "edit" (make-array FileAttribute 0)))
        file (io/file root "run")
        events (atom [])]
    (try
      (spit file "#!/bin/sh\n# keep\nexit 1\n# keep\n")
      (.setExecutable file true)
      (with-open [worker (repl/start root {:event! #(swap! events conj %)})]
        (let [eval! #(repl/text (repl/evaluate worker %))]
          (is (str/starts-with? (eval! "(file/edit \"run\" \"keep\" \"wrong\")") "Error:"))
          (is (str/starts-with? (eval! "(file/edit \"run\" \"gone\" \"wrong\")") "Error:"))
          (eval! "(file/edit \"run\" \"exit 1\" \"exit 0\")")
          (is (= "#!/bin/sh\n# keep\nexit 0\n# keep\n" (slurp file)))
          (is (.canExecute file))
          (is (= [{:type :edit :path "run" :line 3 :before ["exit 1"] :after ["exit 0"]
                   :removed 1 :added 1}] @events))
          (eval! "(file/write \"src/new.clj\" \"(ns example)\\n\")")
          (is (= "(ns example)\n" (slurp (io/file root "src/new.clj"))))
          (is (str/starts-with? (eval! "(file/write \"../no\" \"bad\")") "Error:"))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-temporary-file-can-be-read-without-a-copy-in-the-project
  (let [root (.toFile (Files/createTempDirectory "view-temporary" (make-array FileAttribute 0)))]
    (try
      (with-open [worker (repl/start root {})]
        (is (str/includes? (repl/evaluate worker "(let [f (str (System/getenv \"TMPDIR\") \"/log\")] (spit f \"rendered\") (file/view f))")
                           "1: rendered"))
        (is (str/includes? (repl/text (repl/evaluate worker "(file/view \"/etc/hosts\")")) "relative to this workspace")))
      (is (empty? (.listFiles root)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
