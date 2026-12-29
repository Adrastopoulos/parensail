(ns parensail.security.sandbox-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.platform :as platform]
            [parensail.repl.host :as repl]
            [parensail.security.sandbox :as sandbox]
            [parensail.session.core :as session])
  (:import [java.lang ProcessHandle]
           [java.net InetAddress ServerSocket StandardProtocolFamily UnixDomainSocketAddress]
           [java.nio.channels ServerSocketChannel]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute]))

(defn- link! [link target]
  (Files/createSymbolicLink (.toPath (io/file link)) (.toPath (io/file target)) (make-array FileAttribute 0)))

(defn- with-directory [f]
  (let [root (.toRealPath (Files/createTempDirectory "sandbox" (make-array FileAttribute 0))
                          (make-array LinkOption 0))]
    (try (f (.toFile root))
         (finally
           (with-open [paths (Files/walk root (make-array java.nio.file.FileVisitOption 0))]
             (run! #(Files/delete ^Path %) (reverse (iterator-seq (.iterator paths)))))))))

(defn- git! [dir & args]
  (let [{:keys [exit out err]}
        (apply sh (concat ["git" "-c" "user.name=Test" "-c" "user.email=test@example.org"
                           "-c" "commit.gpgsign=false" "-c" "core.hooksPath=/dev/null"]
                          args [:dir dir]))]
    (when-not (zero? exit) (throw (ex-info err {})))
    out))

(defn- repository! [dir]
  (.mkdirs dir)
  (git! dir "init" "-q" "-b" "main")
  (spit (io/file dir "file") "one\n")
  (git! dir "add" "file")
  (git! dir "commit" "-q" "-m" "First change")
  dir)

(defn- denied? [result] (some? (:failed result)))

(deftest chosen-external-paths-are-readable-but-not-writable-or-a-way-to-other-files
  (with-directory
    (fn [root]
      (let [workspace (io/file root "project")
            docs (io/file root "docs")
            note (io/file root "note")
            private (io/file root "private")]
        (.mkdirs workspace)
        (.mkdirs docs)
        (spit (io/file docs "guide") "guide")
        (spit note "note")
        (spit private "private")
        (link! (io/file docs "escape") private)
        (link! (io/file workspace "docs") docs)
        (with-open [worker (repl/start workspace {:read-paths [(sandbox/read-path workspace "docs")
                                                               (sandbox/read-path workspace "../note")]})]
          (let [cell #(repl/evaluate worker %)]
            (is (= "[\"guide\" \"guide\" \"note\"]"
                   (cell "(mapv slurp [\"docs/guide\" \"../docs/guide\" \"../note\"])")))
            (is (denied? (cell "(slurp \"docs/escape\")")))
            (is (denied? (cell "(slurp \"../private\")")))
            (is (denied? (cell "(spit \"docs/guide\" \"changed\")")))
            (is (denied? (cell "(spit \"../note\" \"changed\")")))
            (is (not= "0" (cell "(:exit (sh \"ln\" \"../note\" \"hard-link\"))")))))
        (is (= ["guide" "note"] (map slurp [(io/file docs "guide") note])))))))

(deftest a-read-path-cannot-expose-the-home-directory-or-a-parent-of-the-workspace
  (with-directory
    (fn [root]
      (let [workspace (io/file root "project")
            home (System/getProperty "user.home")]
        (.mkdirs workspace)
        (link! (io/file workspace "home") home)
        (doseq [path (into ["/" "~" "~/" "~/.." home "/usr" "home" "." ".."]
                           ;; One directory with two names on macOS.
                           (filter #(.exists (io/file %))) ["/Users" "/System/Volumes/Data/Users"])]
          (is (thrown-with-msg? Exception #"too broad" (sandbox/read-path workspace path)) path))
        (is (thrown-with-msg? Exception #"does not exist" (sandbox/read-path workspace "missing")))
        (is (thrown-with-msg? Exception #"not a regular file" (sandbox/read-path workspace "/dev/null")))))))

(deftest git-reads-a-linked-worktree-without-access-to-its-siblings-or-main-checkout
  (with-directory
    (fn [root]
      (let [main (repository! (io/file root "main"))
            linked (io/file root "linked")
            sibling (io/file root "sibling")]
        (git! main "worktree" "add" "-q" "-b" "topic" (str linked))
        (git! main "worktree" "add" "-q" "-b" "other" (str sibling))
        (git! main "branch" "gone")
        (git! main "pack-refs" "--all")
        (spit (io/file main ".git" "hooks" "local") "hook")
        (with-open [worker (repl/start linked {})]
          (let [cell #(repl/evaluate worker %)
                git #(cell (str "(let [{:keys [exit out err]} (sh \"git\" " % ")] (println err) (print exit out))"))]
            (cell "(spit \"file\" \"two\\n\")")
            (is (str/includes? (git "\"status\" \"--short\" \"--branch\"") "0 ## topic\n M file"))
            (is (str/includes? (git "\"diff\"") "-one\n+two"))
            (is (str/includes? (git "\"show\" \"HEAD\"") "First change"))
            (is (str/includes? (git "\"log\" \"--oneline\" \"main\"") "First change"))
            (doseq [path ["../main/file" "../main/.git/HEAD" "../main/.git/worktrees/sibling/HEAD" "../sibling/file"]]
              (is (denied? (cell (str "(slurp " (pr-str path) ")"))) path))
            (doseq [path [".git" "../main/.git/config" "../main/.git/hooks/local"
                          "../main/.git/worktrees/linked/gitdir" "../main/.git/HEAD"
                          "../main/.git/worktrees/sibling/HEAD"]]
              (is (denied? (cell (str "(spit " (pr-str path) " \"changed\")"))) path))
            (testing "a new file there could give Git on the host commands to run"
              (doseq [path ["../main/.git/MERGE_HEAD" "../main/.git/index.lock"]]
                (is (denied? (cell (str "(spit " (pr-str path) " \"x\")"))) path))
              (is (not= "0" (cell "(:exit (sh \"mkdir\" \"../main/.git/rebase-merge\"))"))))
            (testing "also after Git on the host replaced its files"
              (git! main "checkout" "-q" "-b" "next")
              (is (denied? (cell "(slurp \"../main/.git/HEAD\")"))))
            (testing "packed references change on both sides"
              (is (str/includes? (git "\"branch\" \"-D\" \"gone\"") "Deleted branch gone"))
              (is (= "" (git! main "branch" "--list" "gone")))
              (git! main "branch" "late")
              (git! main "pack-refs" "--all" "--prune")
              (is (str/includes? (git "\"branch\" \"--list\" \"late\"") "late"))
              (is (str/includes? (git "\"log\" \"--oneline\"") "First change")))))))))

(deftest a-git-file-cannot-grant-a-repository-that-does-not-name-the-workspace
  (with-directory
    (fn [root]
      (let [main (repository! (io/file root "main"))
            workspace (io/file root "project")
            metadata (io/file main ".git" "worktrees" "linked")
            unreadable? (fn [gitdir]
                          (spit (io/file workspace ".git") (str "gitdir: " gitdir "\n"))
                          (with-open [worker (repl/start workspace {})]
                            (and (denied? (repl/evaluate worker "(slurp \"../main/.git/config\")"))
                                 (not= "0" (repl/evaluate worker "(:exit (sh \"git\" \"log\"))")))))]
        (git! main "worktree" "add" "-q" (str (io/file root "linked")))
        (.mkdirs workspace)
        (is (unreadable? metadata))
        (is (unreadable? (io/file main ".git")))
        ;; The workspace can forge both of Git's records, but only inside itself.
        (let [forged (io/file workspace "worktrees" "forged")]
          (.mkdirs forged)
          (spit (io/file forged "gitdir") (str (io/file workspace ".git")))
          (spit (io/file forged "commondir") (str (io/file main ".git")))
          (is (unreadable? forged)))))))

(deftest a-cell-cannot-change-or-create-a-repository-s-commands-anywhere-in-the-workspace
  (with-directory
    (fn [workspace]
      (repository! (io/file workspace "nested"))
      (.mkdirs (io/file workspace "bare" "hooks"))
      (.mkdirs (io/file workspace "bare" "worktrees" "project"))
      (.mkdirs (io/file workspace "plain"))
      (.mkdirs (io/file workspace "nested" ".git" "modules" "part"))
      (spit (io/file workspace "nested" ".git" "modules" "part" "config") "")
      (.mkdirs (io/file workspace "nested" ".git" "modules" "libs" "one" "objects"))
      (spit (io/file workspace "nested" ".git" "modules" "libs" "one" "config") "")
      (spit (io/file workspace ".git") "gitdir: ./bare/worktrees/project\n")
      (with-open [worker (repl/start workspace {})]
        (let [cell #(repl/evaluate worker %)]
          (is (denied? (cell "(spit \"nested/.git/config\" \"changed\")")))
          (is (denied? (cell "(spit \"bare/hooks/pre-commit\" \"changed\")")))
          (doseq [command ["\"mkdir\" \"plain/.GIT\"" "\"mv\" \"plain\" \"nested/.git/modules/config\""
                           ;; The configuration in a directory that moves is not a name that a rule knows.
                           "\"mv\" \"nested/.git/modules\" \"moved\"" "\"mv\" \"nested/.git/modules/part\" \"moved\""
                           "\"mv\" \"plain\" \"nested/.git/modules/other\""
                           ;; The name of a submodule is a path, and can have slashes.
                           "\"mv\" \"nested/.git/modules/libs/one\" \"moved\"" "\"mv\" \"plain\" \"nested/.git/modules/libs/two\""
                           "\"ln\" \"nested/.git/config\" \"config\"" "\"mv\" \"nested/.git\" \"moved\""]]
            (is (not= "0" (cell (str "(:exit (sh " command "))"))) command))
          (testing "a commit in a submodule still works"
            (doseq [command ["mkdir -p nested/.git/modules/libs/one/objects/ab" "mkdir nested/.git/modules/part/rebase-merge"
                             "touch nested/.git/modules/libs/one/index.lock"]]
              (is (= "0" (cell (format "(:exit (sh %s))" (pr-str command)))) command)))
          (is (= "nil" (cell "(spit \"nested/.gitignore\" \"target\")"))))))))

(deftest a-repository-deep-in-the-workspace-under-another-name-is-protected
  (with-directory
    (fn [workspace]
      (.mkdirs (io/file workspace "build" "store"))
      (spit (io/file workspace ".git") "gitdir: ./build/store\n")
      (with-open [worker (repl/start workspace {})]
        (is (denied? (repl/evaluate worker "(spit \"build/store/config\" \"changed\")")))
        (is (not= "0" (repl/evaluate worker "(:exit (sh \"mv\" \"build/store\" \"moved\"))")))))))

(deftest a-directory-that-took-the-place-of-a-chosen-program-is-not-readable
  (with-directory
    (fn [root]
      (let [workspace (doto (io/file root "project") .mkdir)
            program (doto (io/file root "tools" "program") .mkdirs)]
        (spit (io/file program "private") "private")
        (with-open [worker (repl/start workspace {:executables [(str program)]})]
          (is (denied? (repl/evaluate worker "(slurp \"../tools/program/private\")"))))))))

(deftest swift-runs-and-compiles-but-its-programs-stay-in-the-sandbox
  (when (get-in (platform/developer-tools) [:env "SDKROOT"])
    (with-directory
      (fn [root]
        (let [workspace (doto (io/file root "my project") .mkdir)
              private (doto (io/file root "private") (spit "private"))]
          (spit (io/file workspace "a.swift")
                (str "import Foundation\nimport PDFKit\n"
                     "print(PDFDocument().pageCount, (try? String(contentsOfFile: " (pr-str (str private)) ", encoding: .utf8)) ?? \"no file\")\n"
                     "print(FileManager.default.createFile(atPath: " (pr-str (str (io/file root "new"))) ", contents: nil))\n"))
          (with-open [web (ServerSocket. 0 5 (InetAddress/getLoopbackAddress))
                      worker (repl/start workspace {})]
            (spit (io/file workspace "net.c")
                  (format (str "#include <arpa/inet.h>\n#include <stdio.h>\nint main() { struct sockaddr_in a = {.sin_family = AF_INET, .sin_port = htons(%d)};\n"
                               "inet_aton(\"127.0.0.1\", &a.sin_addr); printf(\"%%d\", connect(socket(AF_INET, SOCK_STREAM, 0), (void *)&a, sizeof a)); }")
                          (.getLocalPort web)))
            (doseq [[line expected] {"swift a.swift" "0 no file\nfalse\n"
                                     "swiftc a.swift -o a && ./a" "0 no file\nfalse\n"
                                     "clang net.c -o net && ./net" "-1"}]
              (is (= (pr-str expected) (repl/evaluate worker (format "(sh! %s)" (pr-str line)))) line)))
          (is (not (.exists (io/file root "new")))))))))

(deftest a-cell-reaches-no-other-program
  (with-directory
    (fn [root]
      (let [address (str (io/file root "s"))]
        (with-open [web (ServerSocket. 0 5 (InetAddress/getLoopbackAddress))
                    local (.bind (ServerSocketChannel/open StandardProtocolFamily/UNIX) (UnixDomainSocketAddress/of address))
                    worker (repl/start root {})]
          (is (.isOpen local))
          (doseq [form [(format "(java.net.Socket. \"127.0.0.1\" %d)" (.getLocalPort web))
                        (format "(java.nio.channels.SocketChannel/open (java.net.UnixDomainSocketAddress/of %s))" (pr-str address))]]
            (is (denied? (repl/evaluate worker form)) form))
          (is (not= "0" (repl/evaluate worker (format "(:exit (sh \"kill\" \"-0\" \"%d\"))" (.pid (ProcessHandle/current)))))))))))

(deftest java-can-list-its-open-descriptors-so-that-a-command-starts-fast
  ;; Without the list it closes a million possible ones before each command.
  (with-directory
    (fn [root]
      (with-open [worker (repl/start root {})]
        (is (= "true" (repl/evaluate worker "(pos? (count (.list (io/file \"/dev/fd\"))))")))))))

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
