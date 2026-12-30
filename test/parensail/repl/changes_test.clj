(ns parensail.repl.changes-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [parensail.repl.changes :as changes])
  (:import [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute PosixFilePermissions]))

(deftest cumulative-review
  (let [t (changes/tracker) p "-L; $(echo nope) ' \u2603" original "a\nold\nb\n"]
    (is (= [] (changes/report t)))
    (changes/record! t p original "middle")
    (changes/record! t p "outside edit" "a\n雪🌊\nb\n")
    (is (= [{:path p :status :modified}] (changes/report t)))
    (is (= "--- before\n+++ after\n@@ -1,3 +1,3 @@\n a\n-old\n+雪🌊\n b\n"
           (changes/report t p)))
    (changes/record! t p "ignored" original)
    (is (= :reverted (:status (first (changes/report t)))))
    (is (str/includes? (changes/report t p) "Reverted"))))

(deftest missing-and-empty
  (let [t (changes/tracker)]
    (doseq [p [nil 1 "" "/absolute" "a/../b" ".." "../" "../a/../b" "./a" "a\u0000" "a\nb"]]
      (is (thrown? clojure.lang.ExceptionInfo (changes/record! t p nil ""))))
    (is (thrown? clojure.lang.ExceptionInfo (changes/report t "untracked")))
    (changes/record! t "a" nil "")
    (is (str/includes? (changes/report t "a") "empty"))
    (changes/record! t "a" "" "new")
    (changes/record! t "b" "old" "")
    (is (= [:created :modified] (mapv :status (changes/report t))))
    (is (str/includes? (changes/report t "a") "+new"))
    (is (str/includes? (changes/report t "b") "-old"))))

(deftest bounded-reviews
  (let [t (changes/tracker) full (.repeat "🌊" 262144)]
    (changes/record! t "a" (str full "!") "x")
    (changes/record! t "a" "x" "y")
    (changes/record! t "b" full "x")
    (is (= [:unavailable :unavailable] (mapv :status (changes/report t))))
    (changes/record! t "b" "x" full)
    (is (= :reverted (:status (second (changes/report t))))))
  (let [t (changes/tracker)]
    (changes/record! t "x" nil (.repeat "🌊" 20000))
    (let [s (changes/report t "x")]
      (is (< (count s) 16100))
      (is (str/includes? s "[diff clipped]"))
      (is (not (str/includes? s "�"))))
    (doseq [i (range 64)] (changes/record! t (str i) nil "ok"))
    (is (= :file-limit (:reason (last (changes/report t)))))
    (is (thrown? clojure.lang.ExceptionInfo (changes/report t "63")))))

(deftest private-inputs
  (let [t (changes/tracker) inputs (atom [])
        inspect (fn [& paths]
                  (doseq [name paths]
                    (let [p (Path/of name (make-array String 0))]
                      (swap! inputs conj p)
                      (is (not (.startsWith (.toRealPath p (make-array LinkOption 0))
                                            (.toPath (.getCanonicalFile (java.io.File. "."))))))
                      (is (= "rwx------" (PosixFilePermissions/toString
                                          (Files/getPosixFilePermissions (.getParent p) (make-array LinkOption 0)))))
                      (is (not (Files/isSymbolicLink p)))
                      (is (= "rw-------" (PosixFilePermissions/toString
                                          (Files/getPosixFilePermissions p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))))))
        real-diff @#'changes/unified]
    (changes/record! t "file" "first" "last")
    (with-redefs-fn {#'changes/unified (fn [a b] (inspect a b) (real-diff a b))}
      #(is (str/includes? (changes/report t "file") "+last")))
    (with-redefs-fn {#'changes/unified (fn [a b] (inspect a b) (throw (ex-info "failed" {})))}
      #(is (thrown? clojure.lang.ExceptionInfo (changes/report t "file"))))
    (is (= 4 (count (distinct @inputs))))
    (doseq [p (concat @inputs (distinct (map #(.getParent %) @inputs)))]
      (is (Files/notExists p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))))
