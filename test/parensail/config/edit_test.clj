(ns parensail.config.edit-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.config.edit :as edit])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private text
  ";; mine {:not \"this\"}
{:provider :a ; the fast one }
 #_ #_ :old {:x 1}
 :model \"m}\", :when #inst \"2026-01-01\" :mine #my/tag [1 {:a \\}}]
 :providers {:a {:protocol :openai-chat :base-url \"http://localhost:1/v1\"} ; keep }
             ;; the last line is a comment }
             }
 :x #{1}}
;; end
")

(defn- lines [text] (set (str/split-lines text)))

(deftest a-change-keeps-each-comment-and-each-other-entry
  (let [added (edit/put text [:providers :b] {:base-url "https://example.org/v1"})
        both (-> added (edit/put [:provider] :b) (edit/put [:providers :a :model] "n") (edit/put [:new] 1))
        read-all #(edn/read-string {:default tagged-literal} %)]
    (is (= {:base-url "https://example.org/v1"} (get-in (read-all both) [:providers :b])))
    (is (= [:b "n" 1 "m}"] ((juxt :provider (comp :model :a :providers) :new :model) (read-all both))))
    (is (= (lines text) (into #{} (remove #(str/includes? % ":b {")) (lines added))))
    (is (= text (edit/remove added [:providers :b])))
    (doseq [comment ["; the fast one }" "; keep }" ";; the last line is a comment }" ";; end" "#_ #_ :old {:x 1}"]]
      (is (str/includes? both comment)))))

(deftest small-maps-and-missing-entries
  (is (= "{:a {:b 1}}" (edit/put "{}" [:a :b] 1)))
  (is (= "{:a 1\n :b 2}" (edit/put "{:a 1}" [:b] 2)))
  (is (= "{:a 1}" (edit/remove "{:a 1}" [:b :c])))
  (is (= "{:a {:b 1}}" (edit/remove "{:a {:b 1\n     :c 2}}" [:a :c])))
  (is (= {:a 1} (edn/read-string (edit/remove "{:a 1 ; one\n :b 2}" [:b]))))
  (doseq [other ["[1]" "" "{:a 1" "#:x{:a 1}"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"by hand" (edit/put other [:b] 1)))))

(deftest a-changed-file-keeps-its-rights-and-the-link-to-it
  (let [dir (.toFile (Files/createTempDirectory "edit" (make-array FileAttribute 0)))
        real (io/file dir "real.edn"), link (io/file dir "config.edn")]
    (try
      (spit real "{:a 1}")
      (Files/setPosixFilePermissions (.toPath real) (PosixFilePermissions/fromString "rw-r-----"))
      (Files/createSymbolicLink (.toPath link) (.toPath real) (make-array FileAttribute 0))
      (edit/update! link #(edit/put % [:a] 2))
      (is (= "{:a 2}" (slurp real)))
      (is (Files/isSymbolicLink (.toPath link)))
      (is (= "rw-r-----" (PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath real) (make-array LinkOption 0)))))
      (is (thrown? clojure.lang.ExceptionInfo (edit/update! link #(do (spit real "{:b 1}") (edit/put % [:a] 3)))))
      (is (= "{:b 1}" (slurp real)))
      (is (= 2 (count (.listFiles dir))) "no other file stays")
      (finally (run! io/delete-file (reverse (file-seq dir)))))))
