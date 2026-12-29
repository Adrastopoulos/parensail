(ns parensail.workspace.scratch-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.workspace.process :as process]
            [parensail.workspace.scratch :as scratch])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- other-process
  "Another Parensail that has a temporary directory. Returns the process and the directory."
  []
  (let [code (pr-str '(do (require 'parensail.workspace.scratch)
                          (println (parensail.workspace.scratch/create!))
                          (read-line)))
        proc (.start (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java")
                                                       "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" code]))]
    [proc (.readLine (io/reader (.getInputStream proc)))]))

(deftest the-directories-of-a-killed-process-are-deleted-and-those-of-a-running-one-stay
  (let [[^Process proc dir] (other-process)
        outside (Files/createTempFile "outside" "" (make-array FileAttribute 0))
        sweep! #(scratch/sweep! @#'process/remove-scratch!)]
    (try
      (is (str/includes? dir "/parensail/tmp/"))
      (spit (io/file dir "file") "text")
      (Files/createSymbolicLink (.toPath (io/file dir "link")) outside (make-array FileAttribute 0))
      (process/scratch!)
      (sweep!)
      (is (= "text" (slurp (io/file dir "file"))))
      (.destroyForcibly proc)
      (.waitFor proc)
      (sweep!)
      ;; Another process that is deleting the same directory can need a moment more.
      (is (loop [tries 250]
            (cond (not (.exists (.getParentFile (io/file dir)))) true
                  (zero? tries) false
                  :else (do (Thread/sleep 20) (recur (dec tries))))))
      (is (Files/exists outside (make-array java.nio.file.LinkOption 0)))
      (finally (.destroyForcibly proc) (Files/deleteIfExists outside)))))
