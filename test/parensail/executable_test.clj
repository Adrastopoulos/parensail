(ns parensail.executable-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.security.sandbox :as sandbox]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest only-the-selected-executable-is-available-to-both-worker-and-project-commands
  (let [attrs (make-array FileAttribute 0)
        dir (.toFile (Files/createTempDirectory "exec-test" attrs))
        workspace (doto (io/file dir "project") .mkdir)
        tools (doto (io/file dir "test tools") .mkdir)
        selected (io/file tools "run-sample")
        sibling (io/file tools "other")]
    (try
      (spit selected "#!/bin/sh\nprintf sample")
      (.setExecutable selected true)
      (spit sibling "private")
      (let [s (session/open-session {:workspace workspace :executables [(.getPath selected)] :event! identity})]
        (try
          (is (= "\"sample\"" (session/evaluate! s "(:out (project/run \"run-sample\"))")))
          (is (= "\"sample\"" (session/evaluate! s "(:out (sh \"run-sample\"))")))
          (is (= "false" (session/evaluate! s (str "(zero? (:exit (project/run \"cat\" " (pr-str (.getPath sibling)) ")))"))))
          (is (= "false" (session/evaluate! s (str "(zero? (:exit (sh \"touch\" " (pr-str (.getPath selected)) ")))"))))
          (finally ((:close! s)))))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))

(deftest selected-executables-must-resolve-outside-the-untrusted-workspace
  (let [attrs (make-array FileAttribute 0)
        dir (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "exec-" attrs))
        root (io/file dir "project")
        tools (io/file dir "project tools")
        link (io/file dir "alias")
        tool (io/file tools "my tool")
        local (io/file root "local")
        colon (io/file tools "bad:name")
        path #(.getAbsolutePath %)]
    (try
      (.mkdir root)
      (.mkdir tools)
      (doseq [f [tool local colon]]
        (spit f "fixture")
        (is (.setExecutable f true)))
      (is (= (.getCanonicalPath tool) (sandbox/executable root (path tool))))
      (doseq [bad [nil "" "local" "../project tools/my tool" (path tools) (path local)
                   (path colon) (path (io/file tools "missing"))]]
        (is (thrown? clojure.lang.ExceptionInfo (sandbox/executable root bad))))
      (doseq [target [tool local colon]]
        (Files/createSymbolicLink (.toPath link) (.toPath (.getAbsoluteFile target)) attrs)
        (if (= target tool)
          (is (= (.getCanonicalPath tool) (sandbox/executable root (path link))))
          (is (thrown? clojure.lang.ExceptionInfo (sandbox/executable root (path link)))))
        (io/delete-file link))
      (is (.setExecutable tool false false))
      (is (thrown? clojure.lang.ExceptionInfo (sandbox/executable root (path tool))))
      (finally
        (doseq [f [link tool local colon tools root dir]]
          (Files/deleteIfExists (.toPath f)))))))
