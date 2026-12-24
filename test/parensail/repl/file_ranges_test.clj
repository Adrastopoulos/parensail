(ns parensail.repl.file-ranges-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.repl.files :as file])
  (:import [java.nio.file Files NoSuchFileException]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn- with-file [f]
  (let [root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "ranges-" (make-array FileAttribute 0)))
        path (str (io/file root "source"))]
    (try (f path)
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest numbered-windows
  (with-file
    (fn [path]
      (file/write path "first\r\n\r\nλ 🔍\rfinal")
      (is (= "2: \n3: λ 🔍" (file/lines path 2 3)))
      (is (= "4: final" (file/lines path 4 6)))
      (doseq [[a b] [[0 1] [3 2] [1 101] [1.5 3] [nil 1] [1 "2"] [5 5]]]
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
          (is (= mode (Files/getPosixFilePermissions p (make-array java.nio.file.LinkOption 0))))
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
