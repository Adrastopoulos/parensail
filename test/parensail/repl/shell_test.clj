(ns parensail.repl.shell-test
  "What the input of a command does to its result."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.shell :refer [sh sh!]]
            [parensail.workspace.process :as process])
  (:import [java.io File InputStream IOException PipedInputStream PipedOutputStream StringReader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-directory! [f]
  (let [root (.toFile (Files/createTempDirectory "parensail" (make-array FileAttribute 0)))]
    (try (f root)
         (finally (doseq [file (reverse (file-seq root))] (io/delete-file file))))))

(defn- problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- in-time!
  "The result of f, or :hangs. Only time can end the wait for a command that hangs."
  [f]
  (process/bounded 20000 f :hangs))

(defn- failing-after
  "An input that has this text and then fails."
  ^InputStream [^String text]
  (let [bytes (io/input-stream (.getBytes text))
        next! #(let [n (%)] (if (neg? n) (throw (IOException. "The disk is gone")) n))]
    (proxy [InputStream] []
      (read
        ([] (next! #(.read bytes)))
        ([to] (next! #(.read bytes ^bytes to)))
        ([to offset length] (next! #(.read bytes ^bytes to (int offset) (int length))))))))

(deftest an-input-file-that-cannot-be-read-is-named-and-the-command-does-not-run
  (with-directory!
    (fn [root]
      (let [missing (io/file root "not-yet-built.csv")
            effect (io/file root "effect")]
        (doseq [run [sh sh!], ^File in [missing root]]
          (is (str/includes? (str (problem #(run "touch effect; cat" :in in :dir root))) (.getAbsolutePath in)))
          (is (not (.exists effect))))))))

(deftest an-input-that-fails-on-the-way-is-no-end-of-the-input
  (doseq [run [sh sh!]]
    (is (str/includes? (str (problem #(run "cat" :in (failing-after "one\n")))) "The disk is gone"))))

(deftest a-command-gets-each-kind-of-input
  (with-directory!
    (fn [root]
      (let [file (io/file root "lines")
            count-lines #(str/trim (sh! "wc -l" :in %))]
        (spit file "")
        (is (= {:exit 0 :out "" :err ""} (sh "cat" :in file)))
        (is (= "0" (count-lines file)))
        (spit file "one\ntwo\n")
        (is (= "2" (count-lines file)))
        (is (= "2" (count-lines "one\ntwo\n")))
        (is (= "2" (count-lines (.getBytes "one\ntwo\n"))))
        (with-open [in (io/input-stream file)] (is (= "2" (count-lines in))))
        (doseq [in [(StringReader. "é") (char-array "é")]]
          (is (= "é" (sh! "cat" :in in :in-enc "ISO-8859-1"))))
        (is (= "é" (sh! "cat" :in "é" :in-enc "ISO-8859-1" :out-enc "ISO-8859-1")))
        (is (= "" (sh! "cat")))))))

(deftest a-command-can-end-before-its-input
  (with-directory!
    (fn [root]
      (let [large (io/file root "large")
            pipe (io/file root "pipe")
            endless (proxy [InputStream] []
                      (read
                        ([] 10)
                        ([to] (alength ^bytes to))
                        ([_ _ length] length)))]
        (with-open [out (io/writer large)]
          (dotimes [_ 200000] (.write out "a line of the input\n")))
        (is (= {:exit 0 :out "a line of the input\n" :err ""} (in-time! #(sh "head -n 1" :in large))))
        (is (= 0 (:exit (in-time! #(sh "head -c 1" :in endless)))))
        (is (= "" (in-time! #(sh! "true" :in large))))
        (with-open [writer (PipedOutputStream.), waiting (PipedInputStream. writer)]
          (.write writer (.getBytes "first\n"))
          (.flush writer)
          (is (= "first\n" (in-time! #(sh! "head -n 1" :in waiting))) "The rest of this input never comes."))
        (is (zero? (:exit (sh "mkfifo" "pipe" :dir root))))
        (is (= "" (in-time! #(sh! "true" :in pipe))) "Nobody writes to this pipe.")))))
