(ns parensail.repl.files-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest two-far-apart-changes-remain-reviewable-without-workspace-snapshots
  (let [root (.toFile (Files/createTempDirectory "review" (make-array FileAttribute 0)))
        events (atom []) file (io/file root "item")]
    (try
      (spit file (str "old head\n" (.repeat "unchanged\n" 50) "old tail\n"))
      (with-open [worker (repl/start root {:event! #(swap! events conj %)})]
        (let [call #(repl/evaluate worker %)]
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
        (let [eval! #(repl/evaluate worker %)]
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
