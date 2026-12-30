(ns support.runner
  "The two steps of bin/test. Each test namespace still runs in its own JVM."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as test]
            [clojure.tools.namespace.file :as file]
            [cognitect.test-runner :as runner])
  (:import [java.io File]))

(defn- stop! [message]
  (binding [*out* *err*] (println message))
  (System/exit 1))

(defn- no-tests! [n]
  (stop! (str "No test ran in " n ". Give a test namespace such as parensail.config-test. "
              "List the files with: find test -name '*_test.clj'")))

(defn- select-part [names requested part]
  (let [[_ a b] (re-matches #"([1-9][0-9]*)/([1-9][0-9]*)" part)
        index (some-> a parse-long)
        total (some-> b parse-long)]
    (when-not (and index total (<= index total))
      (stop! "Give PART as the part number and the number of parts, such as 1/2."))
    (let [chosen (take-nth total (drop (dec index) names))]
      (when-not (seq chosen) (stop! (str "PART=" part " left no tests. Use fewer parts or run without PART.")))
      ;; A misspelled or empty namespace is still an error on the part that skips it.
      (doseq [n (remove (set chosen) requested)]
        (require n)
        (when-not (some (comp :test meta) (vals (ns-publics n))) (no-tests! n)))
      chosen)))

(defn- test-name [^File path]
  (let [n (second (file/read-file-ns-decl path))]
    (when-not (and (simple-symbol? n) (= path (io/file "test" (str (str/replace (munge (str n)) "." "/") ".clj"))))
      (stop! (str "The test namespace must match its file: " path)))
    n))

(defn- prepare! [args]
  (let [files (filter #(and (.isFile ^File %) (str/ends-with? (.getName ^File %) "_test.clj")) (file-seq (io/file "test")))
        names (mapv test-name (sort-by #(.length ^File %) > files))
        available (set names)
        requested (distinct (map symbol args))
        selected (or (seq requested) names)
        part (System/getenv "PART")]
    (when (empty? names) (stop! "No test files found. Add a *_test.clj file under test."))
    (doseq [n requested] (when-not (available n) (no-tests! n)))
    (run! compile '[parensail.main parensail.image.start parensail.image.main parensail.repl.worker parensail.protocol.acp parensail.protocol.a2a.sdk
                    parensail.protocol.workspace parensail.session.owner])
    (spit "target/running/names" (str (str/join "\n" (if (str/blank? part) selected (select-part selected requested part))) "\n"))))

(defn- run-one! [n]
  (let [{:keys [test pass fail error] :as result} (runner/test {:namespace #{(symbol n)}})]
    (when (zero? test) (no-tests! n))
    (spit (io/file "target/running" (str n ".counts")) (str test " " (+ pass fail error) "\n"))
    (System/exit (if (test/successful? result) 0 1))))

(defn -main [step & args]
  (case step
    "prepare" (prepare! args)
    "run" (run-one! (first args))))
