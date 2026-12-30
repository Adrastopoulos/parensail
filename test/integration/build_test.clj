(ns integration.build-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-build-changes-nothing-in-a-directory-that-is-in-use
  (let [root (.toFile (Files/createTempDirectory "build" (make-array FileAttribute 0)))
        source (io/file root "src/parensail/main.clj")
        files #(set (map str (file-seq root)))]
    (try
      (io/make-parents source)
      (spit source "local")
      ;; Without the refusal, this file ends the build after it has copied the sources.
      (spit (io/file root "deps") "")
      (let [before (files)]
        (doseq [libraries [[] [(str (io/file root "deps"))]]]
          (let [{:keys [exit err]} (apply sh "bin/build" (str root) libraries)]
            (is (= 1 exit))
            (is (str/includes? err "not empty"))
            (is (= "local" (slurp source)))
            (is (= before (files))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
