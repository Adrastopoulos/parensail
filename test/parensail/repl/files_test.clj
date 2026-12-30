(ns parensail.repl.files-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.files :as file]
            [parensail.repl.host :as repl])
  (:import [java.nio.file Files NoSuchFileException]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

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

(deftest edits-in-an-added-directory-complete-and-remain-reviewable
  (let [parent (.getCanonicalFile (.toFile (Files/createTempDirectory "file-added" (make-array FileAttribute 0))))
        [root added] (mapv #(doto (io/file parent %) .mkdir) ["root" "added"])
        [a b c] (mapv #(io/file added %) ["a" "b" "c"])
        source #(pr-str (str %))]
    (try
      (run! #(spit % "draft") [a b])
      (with-open [worker (repl/start root {:dirs [(str added)]})]
        (let [cell #(repl/text (repl/evaluate worker %))
              batch #(cell (format "(mapv :changed (file/edit {%s [[\"draft\" \"ready\"]] %s [[\"%s\" \"ready\"]]}))"
                                   (source a) (source b) %))]
          (is (str/includes? (batch "absent") "Error:"))
          (is (= ["draft" "draft"] (mapv slurp [a b])))
          (is (= "[true true]" (batch "draft")))
          (is (= ["ready" "ready"] (mapv slurp [a b])))
          (is (= "true" (cell (format "(:changed (file/write %s \"new\"))" (source c)))))
          (is (= "new" (slurp c)))
          (is (= "[:modified :modified :created]" (cell "(mapv :status (file/changes))")))
          (is (= "[true true true]"
                 (cell "(mapv #(some? (re-find #\"(?m)^\\+(ready|new)$\" (file/changes (:path %)))) (file/changes))")))
          (is (str/includes? (cell "(file/write (:path (first (file/changes))) \"no\")") "Error:"))
          (is (= "ready" (slurp a)))))
      (finally (run! io/delete-file (reverse (file-seq parent)))))))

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

(defn- with-file [f]
  (let [root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "ranges-" (make-array FileAttribute 0)))
        path (str (io/file root "source"))]
    (try (f path)
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- permissions [path]
  (Files/getPosixFilePermissions path (make-array java.nio.file.LinkOption 0)))

(deftest new-files-follow-the-umask-and-replacements-keep-the-mode
  (with-file
    (fn [path]
      (let [p (.toPath (io/file path))
            ordinary (Files/createFile (.resolveSibling p "ordinary") (make-array FileAttribute 0))
            mode (PosixFilePermissions/fromString "rw-r-----")]
        (file/write path "first")
        (is (= (permissions ordinary) (permissions p)))
        (Files/setPosixFilePermissions p mode)
        (file/write path "second")
        (is (= mode (permissions p)))
        (file/edit path "second" "third")
        (is (= mode (permissions p)))))))

(deftest numbered-windows
  (with-file
    (fn [path]
      (file/write path "first\r\n\r\nλ 🔍\rfinal")
      (is (= "2: \n3: λ 🔍" (file/lines path 2 3)))
      (is (= "4: final" (file/lines path 4 6)))
      (doseq [[a b] [[0 1] [3 2] [1 501] [1.5 3] [nil 1] [1 "2"] [5 5]]]
        (is (thrown? clojure.lang.ExceptionInfo (file/lines path a b))))
      (let [prefix (apply str (repeat 511 "x"))]
        (binding [file/*changed!* #(is (= prefix (first (:after %))))]
          (file/write path (str prefix "🔍" (apply str (repeat 80000 "z")) "\nend\n")))
        (is (= (str "1: " prefix "…") (file/lines path 1 1)))
        (is (= "2: end" (file/lines path 2 10)))
        (is (thrown? clojure.lang.ExceptionInfo (file/lines path 3 3)))))))

(deftest atomic-snapshot-and-preview
  (with-file
    (fn [path]
      (let [p (.toPath (io/file path))
            mode (PosixFilePermissions/fromString "rwx------")
            events (atom [])]
        (file/write path "keep\r\nαβ\r\ntail")
        (Files/setPosixFilePermissions p mode)
        (binding [file/*changed!* #(swap! events conj %)]
          (is (:changed (file/edit path [["β" "α"] ["α" "β"]])))
          (is (= "keep\r\nβα\r\ntail" (Files/readString p)))
          (is (= mode (permissions p)))
          (is (false? (:changed (file/edit path "βα" "βα"))))
          (is (= [{:line 2 :before ["αβ"] :after ["βα"] :removed 1 :added 1}]
                 (mapv #(dissoc % :path) @events)))
          (is (:changed (file/edit path "βα\r\n" "")))
          (is (= "keep\r\ntail" (Files/readString p))))))))

(deftest failed-edits-are-actionable-and-never-commit
  (with-file
    (fn [path]
      (let [original "start\r\naaaaaaaa\r\n  billing λ\r\nprivate tail"
            previews (atom [])]
        (file/write path original)
        (binding [file/*changed!* #(swap! previews conj %)]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"2:1, 2:2, 2:3, 2:4, 2:5(?!, 2:6)"
                                (file/edit path "aa" "no")))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"billing λ.*3:3"
                                (file/edit path "billing λ\nmissing" "no")))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Overlapping"
                                (file/edit path [["start" "x"] ["art" "y"]])))
          (doseq [pairs [nil [] "x" [nil] [["start"]] [["start" 42]] [[1 "b"]] [["" "x"]]
                         [["start" "x"] ["x" "y"]] [["start" "x"] ["aa" "z"]]
                         [["start" "x"] ["start" "y"]]]]
            (is (thrown? clojure.lang.ExceptionInfo (file/edit path pairs))))
          (is (empty? @previews))
          (is (= original (Files/readString (.toPath (io/file path))))))))))

(deftest missing-is-not-empty
  (with-file
    (fn [path]
      (is (thrown? clojure.lang.ExceptionInfo (file/write path nil)))
      (is (thrown? NoSuchFileException (file/lines path 1 2)))
      (is (thrown? NoSuchFileException (file/edit path "x" "y")))
      (is (:changed (file/write path "")))
      (is (false? (:changed (file/write path ""))))
      (is (thrown? clojure.lang.ExceptionInfo (file/lines path 1 1)))
      (is (thrown? clojure.lang.ExceptionInfo (file/edit path "" "x")))
      (is (thrown? clojure.lang.ExceptionInfo (file/lines (.getAbsolutePath (io/file path)) 1 1)))
      (is (thrown? clojure.lang.ExceptionInfo (file/lines nil 1 1)))
      (file/write path "\n")
      (is (= "1: " (file/lines path 1 2))))))

(defn- preview [original expected & args]
  (let [path (str "preview-" (random-uuid))
        events (atom [])]
    (try
      (spit path original)
      (binding [file/*changed!* #(swap! events conj %)]
        (is (= {:path path :changed (not= original expected)} (apply file/edit path args))))
      (is (= expected (slurp path)))
      (is (= (if (= original expected) [] [path]) (mapv :path @events)))
      (dissoc (first @events) :path)
      (finally (.delete (java.io.File. path))))))

(deftest shifted-disjoint-edits
  (let [event (preview "a\r\nb\r\nc\r\nd\r\ne\r\nf" "a\r\nx\r\ny\r\nb\r\nd\r\ne\r\nF"
                       [["f" "F"] ["a\r\n" "a\r\nx\r\ny\r\n"] ["c\r\n" ""]])]
    (is (= [2 2 3] ((juxt :line :removed :added) event)))
    (is (= [{:old-line 2 :line 2 :before [] :after ["x" "y"] :removed 0 :added 2}
            {:old-line 3 :line 5 :before ["c"] :after [] :removed 1 :added 0}
            {:old-line 6 :line 7 :before ["f"] :after ["F"] :removed 1 :added 1}]
           (:hunks event)))))

(deftest shared-lines-and-adjacent-ranges
  (is (= {:line 1 :before ["ab" "cd" "ef"] :after ["A" "BC" "D" "EF"] :removed 3 :added 4}
         (preview "ab\ncd\nef" "A\nBC\nD\nEF"
                  [["a" "A\n"] ["b\nc" "BC\n"] ["d" "D"] ["ef" "EF"]])))
  (is (= {:line 2 :before ["old"] :after ["new"] :removed 1 :added 1}
         (preview "keep\nold" "keep\nnew" "old" "new")))
  (is (nil? (preview "same" "same" [["same" "same"]]))))

(deftest blank-lines-and-joined-lines
  (let [event (preview "ab\ncd\nkeep\nend\n" "abcd\nkeep\nend\n\n"
                       [["b\nc" "bc"] ["end\n" "end\n\n"]])]
    (is (= [[1 1 ["ab" "cd"] ["abcd"]] [5 4 [] [""]]]
           (mapv (juxt :old-line :line :before :after) (:hunks event))))))

(deftest bounded-excerpts
  (let [long-line (str (.repeat "x" 511) "🌊")
        block #(str % "\n" (str/join "\n" (repeat 12 long-line)))
        pairs (mapv #(vector (block %) (str (block (+ 4 %)) "!")) (range 4))
        join #(str/join "\nkeep\n" (map % pairs))
        event (preview (join first) (join second) pairs)]
    (doseq [side [:before :after]]
      (is (= 8 (count (mapcat side (:hunks event)))))
      (is (= (.repeat "x" 511) (second (side (first (:hunks event)))))))))

(deftest rejected-edits-are-atomic
  (let [path (str "preview-" (random-uuid))]
    (try
      (spit path "abc")
      (binding [file/*changed!* (fn [_] (is false "Unexpected change event"))]
        (doseq [old ["bc" "missing"]]
          (is (thrown? clojure.lang.ExceptionInfo (file/edit path [["ab" "A"] [old "B"]])))
          (is (= "abc" (slurp path)))))
      (finally (.delete (java.io.File. path))))))

(deftest clipped-but-counted
  (let [pairs (mapv #(vector (str "old" %) (str "new" %)) (range 6))
        join #(str/join "\nkeep\n" (map % pairs))
        event (preview (join first) (join second) pairs)]
    (is (= [6 6] ((juxt :added :removed) event)))
    (is (= [1 3 5 7] (mapv :line (:hunks event))))
    (is (not (str/includes? (pr-str event) "keep")))))
