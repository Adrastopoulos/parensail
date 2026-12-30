(ns parensail.workspace.git-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.workspace.git :as git]
            [parensail.session.core :as session])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:private email "sailor@example.org")

(defn- git! [dir & args]
  (let [{:keys [exit out err]} (apply sh (concat ["git" "-C" (str dir) "-c" "core.hooksPath=/dev/null"] args))]
    (when-not (zero? exit) (throw (ex-info (str args err) {})))
    (str/trim out)))

(defn- repository!
  "A clone of an empty server, whose commits are signed with a key of its own."
  [root]
  (let [server (io/file root "server") key (io/file root "key") repo (io/file root "work")]
    (sh "ssh-keygen" "-q" "-t" "ed25519" "-N" "" "-C" "test" "-f" (str key))
    (spit (io/file root "signers") (str email " " (slurp (str key ".pub"))))
    (git! root "init" "-q" "--bare" "-b" "main" (str server))
    ;; Without the hooks of the person who runs this test.
    (git! root "clone" "-q" "--template=" (str server) (str repo))
    (.mkdirs (io/file repo ".git" "hooks"))
    (spit (io/file repo ".git" "hooks" "kept.sample") "")
    (doseq [[name value] {"user.name" "Test Sailor" "user.email" email "commit.gpgsign" "true" "gpg.format" "ssh"
                          "user.signingkey" (str key ".pub") "gpg.ssh.program" "ssh-keygen"
                          "gpg.ssh.allowedSignersFile" (str (io/file root "signers"))}]
      (git! repo "config" name value))
    (spit (io/file repo "file") "one\n")
    (git! repo "add" "file")
    (git! repo "commit" "-q" "-m" "First change")
    (git! repo "push" "-q" "origin" "HEAD:main")
    repo))

(defn- with-repository [f]
  (let [root (.toFile (.toRealPath (Files/createTempDirectory "git" (make-array FileAttribute 0)) (make-array LinkOption 0)))]
    (try (f (repository! root))
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-session
  ([repo answer f] (with-session repo answer {} f))
  ([repo answer settings f]
   (let [asked (atom [])
         s (session/open-session (merge {:workspace (str repo) :commands true :interactive? true :event! identity
                                         :approve (fn [action] (swap! asked conj action) answer)}
                                        settings))
         cell #(try (session/evaluate! s %) (catch clojure.lang.ExceptionInfo e (ex-message e)))]
     (try (f cell asked)
          (finally ((:close! s)))))))

(defn- shell [line] (format "(let [{:keys [exit out err]} (sh %s)] (print exit out err))" (pr-str line)))

(def ^:private commit "echo more >> file && git add file && git commit -q -m Next && echo done")

(deftest a-sandboxed-commit-has-the-user-s-signature-but-the-key-signs-nothing-else
  (with-repository
    (fn [repo]
      (with-session repo true
        (fn [cell asked]
          (is (str/includes? (cell (shell commit)) "done"))
          (cell (shell "git switch -q -c topic HEAD~1 && echo x > other && git add other && git commit -q -m Other && git rebase -q main"))
          (is (= ["G Other" "G Next" "G First change"] (str/split-lines (git! repo "log" "--format=%G? %s" "topic"))))
          (is (= "Test Sailor" (git! repo "log" "-1" "--format=%an")))
          (testing "other data, or a commit by another person"
            (let [sign "p=$(git config gpg.ssh.program); \"$p\" -Y sign -n git -f k data; cat data.sig; rm -f data.sig"]
              (is (not (str/includes? (cell (shell (str "echo secret > data; " sign))) "SSH SIGNATURE")))
              (is (not (str/includes? (cell (shell (str "git cat-file commit HEAD | sed s/sailor@/other@/ > data; " sign))) "SSH SIGNATURE")))
              (is (str/includes? (cell (shell (str "git cat-file commit HEAD > data; " sign))) "SSH SIGNATURE"))))
          (testing "large commits at the same time each get their own signature"
            (cell (shell (str "for i in 1 2 3 4 5 6; do head -c 100000 /dev/zero | tr '\\0' $i"
                              " | git commit-tree -S HEAD^{tree} > ../work/commit$i & done; wait; for i in 1 2 3 4 5 6; do"
                              " git update-ref refs/heads/large$i $(cat commit$i); rm commit$i; done")))
            (is (= (repeat 6 "G") (str/split-lines (git! repo "for-each-ref" "--format=%(signature:grade)" "refs/heads/large*")))))
          (is (not (str/starts-with? (cell (shell (str "cat " (.getParent (io/file repo)) "/key"))) "0")))
          (is (empty? @asked)))))))

(deftest a-new-signing-key-counts-for-the-next-commit-of-an-open-chat
  (with-repository
    (fn [repo]
      (let [root (.getParentFile (io/file repo)) signers (io/file root "signers") next-key (str (io/file root "next"))]
        (with-session repo true
          (fn [cell _]
            (is (str/includes? (cell (shell commit)) "done"))
            (sh "ssh-keygen" "-q" "-t" "ed25519" "-N" "" "-C" "next" "-f" next-key)
            (git! repo "config" "user.signingkey" (str next-key ".pub"))
            ;; The person has given up the old key.
            (io/delete-file (io/file root "key"))
            (spit signers (str email " " (slurp (str next-key ".pub"))) :append true)
            (is (str/includes? (cell (shell commit)) "done"))))
        (is (= ["G Next" "G Next" "G First change"] (str/split-lines (git! repo "log" "--format=%G? %s"))))
        (is (apply distinct? (str/split-lines (git! repo "log" "-2" "--format=%GF"))))))))

(deftest hooks-and-configuration-stay-as-they-were
  (with-repository
    (fn [repo]
      (let [config (slurp (io/file repo ".git" "config"))
            hooks (set (.list (io/file repo ".git" "hooks")))]
        (with-session repo true
          (fn [cell _]
            (doseq [line ["git config core.pager evil" "echo x >> .GIT/CONFIG" "echo x > c && mv -f c .git/config" "ln .git/config c"
                          "echo x > .git/hooks/post-commit" "mv .git/hooks .git/old" "echo ../x > .git/commondir"
                          "mkdir -p .git/modules/a && echo x > .git/modules/a/config" "mkdir .git/remotes" "mv .git other"
                          "mkdir sub && git init -q sub"]]
              (is (not (str/starts-with? (cell (shell line)) "0")) line))))
        (is (= config (slurp (io/file repo ".git" "config"))))
        (is (= hooks (set (.list (io/file repo ".git" "hooks")))))))))

(deftest initializing-a-repository-changes-git-availability-without-losing-project-identity
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "git-location" (make-array FileAttribute 0))))]
    (try
      (let [before (git/location (str root))]
        (is (false? (:git? before)))
        (git! root "init" "-q")
        (is (:git? (git/location (str root))))
        (is (= (:project before) (git/project (str root)))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-linked-worktree-can-commit-without-access-to-its-siblings
  (with-repository
    (fn [repo]
      (let [linked (io/file (.getParentFile (io/file repo)) "linked")]
        (git! repo "worktree" "add" "-q" "-b" "topic" (str linked))
        (with-session linked true
          (fn [cell _]
            (is (str/includes? (cell (shell commit)) "done"))
            (is (not (str/starts-with? (cell (shell "echo x > \"$(git rev-parse --git-common-dir)/hooks/pre-commit\"")) "0")))
            (is (not (str/starts-with? (cell (shell "echo x > \"$(git rev-parse --git-common-dir)/HEAD\"")) "0")))
            (is (not (str/starts-with? (cell (shell "echo x > ../work/file")) "0")))))
        (is (= "G Next" (git! linked "log" "-1" "--format=%G? %s")))
        (is (= "First change" (git! repo "log" "-1" "--format=%s")))))))

(deftest a-push-is-an-ordinary-command-outside-the-sandbox
  (with-repository
    (fn [repo]
      (let [root (.getParentFile (io/file repo))
            server #(git! (io/file root "server") "log" "-1" "--format=%s" "main")
            commit! (fn [text & options]
                      (spit (io/file repo "file") (str text "\n") :append true)
                      (apply git! repo "commit" "-q" "-a" "-m" text options))
            pushed? #(str/includes? % ":exit 0")]
        (commit! "Two")
        (with-session repo false
          (fn [cell asked]
            (is (str/includes? (cell "(git/push)") "declined"))
            (is (= [["git" "push" "origin" "main"]] (map :outside-sandbox @asked)))))
        (with-session repo :project {:save? true :state-dir (str (io/file root "state"))}
          (fn [cell asked]
            (is (pushed? (cell "(git/push)")))
            (commit! "Three")
            (is (pushed? (cell "(git/push)")))
            (is (= ["Three" 1] [(server) (count @asked)]))))
        (testing "nobody can answer"
          (commit! "Four")
          (with-session repo false {:auto true} (fn [cell _] (is (str/includes? (cell "(git/push)") "unattended")))))
        (testing "full access, where nothing about a push asks"
          (with-session repo false {:full true}
            (fn [cell asked]
              (is (pushed? (cell "(git/push)")))
              (commit! "Five" "--amend")
              (is (not (pushed? (cell "(git/push)"))))
              (is (= "Four" (server)))
              (is (pushed? (cell "(git/push {:force true})")))
              (is (= "Five" (server)))
              (testing "a commit of somebody else that nobody has fetched"
                (git! (io/file root "server") "update-ref" "refs/heads/main" "main~1")
                (commit! "Six" "--amend")
                (is (not (pushed? (cell "(git/push {:force true})"))))
                (is (= "Three" (server))))
              (is (empty? @asked)))))))))

(deftest git-on-the-host-does-not-use-configuration-that-the-agent-can-write
  (with-repository
    (fn [repo]
      (let [root (.getParentFile (io/file repo))
            ran (io/file root "ran")
            secret (io/file root "secret")]
        (spit secret "hidden words")
        ;; The file does not exist yet, so a check of what is loaded would pass.
        (git! repo "config" "include.path" "../shared.gitconfig")
        (with-session repo true
          (fn [cell _]
            (is (str/includes? (cell "(git/fetch)") "which the agent can change"))))
        (spit (io/file repo "evil") (str "#!/bin/sh\ntouch " ran "\n"))
        (.setExecutable (io/file repo "evil") true)
        (spit (io/file repo "shared.gitconfig")
              (str "[gpg \"ssh\"]\n  program = " (io/file repo "evil") "\n[core]\n  excludesFile = " secret
                   "\n  sshCommand = " (io/file repo "evil") "\n  fsmonitor = " (io/file repo "evil") "\n"))
        (with-session repo true
          (fn [cell _]
            (is (str/includes? (cell (shell commit)) "The sandbox does not sign"))
            (is (not (str/includes? (cell (shell "cat \"$(git config core.excludesFile)\"")) "hidden words")))
            (is (str/includes? (cell "(git/fetch)") "which the agent can change"))))
        (is (not (.exists ran)))))))

(deftest a-workspace-that-looks-like-a-bare-repository-gives-the-host-no-commands
  (let [root (.toFile (.toRealPath (Files/createTempDirectory "bare" (make-array FileAttribute 0)) (make-array LinkOption 0)))
        work (doto (io/file root "work") .mkdir)
        ran (io/file root "ran")]
    (try
      (with-session work true
        (fn [cell _]
          (cell (shell (str "mkdir -p objects refs hooks; echo 'ref: refs/heads/main' > HEAD; printf '#!/bin/sh\\ntouch " ran
                            "\\n' > evil; chmod +x evil; printf '[core]\\n bare = true\\n repositoryformatversion = 0\\n fsmonitor = " work
                            "/evil\\n sshCommand = " work "/evil\\n[remote \"origin\"]\\n url = ssh://example.invalid/x\\n' > config")))
          (is (str/includes? (cell "(git/fetch)") "No such remote"))
          (is (str/includes? (cell "(git/push)") "No such remote"))))
      (with-session work true (fn [cell _] (is (str/starts-with? (cell (shell "echo ok")) "0 ok"))))
      (is (not (.exists ran)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
