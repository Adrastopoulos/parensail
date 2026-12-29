(ns parensail.workspace.directory-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.security.permissions :as permissions]
            [parensail.security.sandbox :as sandbox]
            [parensail.workspace.directory :as workspace])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest where-the-client-starts-does-not-grant-the-worker-an-entire-account
  (let [home (io/file (System/getProperty "user.home"))
        root (.toFile (Files/createTempDirectory "launch" (make-array FileAttribute 0)))
        link (io/file root "alias")]
    (try
      (Files/createSymbolicLink (.toPath link) (.toPath home) (make-array FileAttribute 0))
      (doseq [broad [home (.getParentFile home) (io/file "/") link]]
        (is (sandbox/contains-home? broad))
        (is (thrown? clojure.lang.ExceptionInfo (workspace/start root (str broad)))))
      (is (= (.getCanonicalPath root) (:workspace (workspace/start home (str root)))))
      (is (thrown? clojure.lang.ExceptionInfo (workspace/start root "missing")))
      (finally (io/delete-file link true) (io/delete-file root)))))

(deftest a-directory-change-resolves-a-user-selected-path-without-reusing-workspace-permissions
  (let [root (.toFile (Files/createTempDirectory "folders" (make-array FileAttribute 0)))
        a (doto (io/file root "a") .mkdir)
        b (doto (io/file root "two words") .mkdir)
        registry (commands/registry builtins/all false)
        moved (atom nil)
        settings {:workspace (.getCanonicalPath a) :scratch-origin (str root) :resume "prior"
                  :allow-search true :read-paths ["secret"] :allowed-commands [["make"]]
                  :configured-executables ["/trusted"] :executables ["/trusted" "/other"]}
        call! @(requiring-resolve 'parensail.ui.console/call!)
        app {:registry registry :settings settings :change-directory! #(reset! moved %)}]
    (try
      (let [[[dir _ row]] (commands/completions registry "(cd two" {:directories #(workspace/directories root %)})]
        (is (= ["two words/" "(cd \"two words/\")" "(cd \"two words/"] [dir (:closed row) (:open row)]))
        (is (thrown? clojure.lang.ExceptionInfo (call! (assoc app :busy? true) "cd" [dir])))
        (is (nil? @moved))
        (call! app "cd" [dir]))
      (let [changed (workspace/change settings @moved) policy @(permissions/policy changed)]
        (is (= (.getCanonicalPath b) (:workspace changed)))
        (is (= ["/trusted"] (:executables changed)))
        (is (not (some changed [:resume :read-paths :scratch-origin])))
        (is (= :ask (:search policy)))
        (is (empty? (:commands policy)))
        (is (nil? (workspace/change changed ".")))
        (is (= (.getCanonicalPath a) (:workspace (workspace/change changed "../a")))))
      (finally (io/delete-file a) (io/delete-file b) (io/delete-file root)))))
