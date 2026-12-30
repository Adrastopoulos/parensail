(ns integration.examples-test
  "The files in examples do what they say."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [parensail.platform.program :as program]
            [parensail.security.policy :as policy])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(load-file "examples/programs.clj")
(alias 'programs 'programs)

(defn- runs
  "The programs of a line, each as a line of its own. ? marks an unclear line."
  [line]
  (let [{:keys [programs unclear?]} (programs/of-line line)]
    (cond-> (mapv (fn [{:keys [program args]}] (str/join " " (cons program args))) programs)
      unclear? (conj "?"))))

(deftest text-that-names-a-program-does-not-run-it
  (are [line programs] (= programs (runs line))
    "rg 'export|set|env' src" ["rg export|set|env src"]
    "grep -E \"(export|declare) \" a.sh | head" ["grep -E (export|declare)  a.sh" "head"]
    "rg \"foo; env\" # then env" ["rg foo; env"]
    "echo a\\;env" ["echo a;env"]
    "git commit -m \"Stop git stash && pkill\"" ["git commit -m Stop git stash && pkill"]
    "cat > notes.md <<'EOF'\npkill java\n$(env)\nEOF\nls" ["cat" "ls"]
    "for name in env set export; do echo \"$name\"; done" ["echo $name"]
    "case $x in env|set) ls;; pkill) pwd;; esac; date" ["ls" "pwd" "date"]
    "words=(git stash); echo $((env + 1)) ${words[0]}" ["echo $((env + 1)) ${words[0]}"]
    "[[ $a == env && $b < set ]] && ls" ["ls"]
    "command -v pkill" ["command -v pkill"]
    "ls 2>&1 >env &>> set" ["ls"]))

(deftest a-program-is-found-wherever-the-shell-would-run-it
  (are [line programs] (= programs (runs line))
    "cd x && env" ["cd x" "env"]
    "e\"n\"v; /usr/bin/pk'ill' java" ["env" "pkill java"]
    "echo \"$(git stash)\" `env`" ["git stash" "env" "echo $(git stash) `env`"]
    "x=$(pkill a) y=${z:-$(env)}" ["pkill a" "env"]
    "cat <<EOF\n$(pkill a)\nEOF" ["cat" "pkill a"]
    "diff <(env) b" ["env" "diff <(env) b"]
    "if ! pkill a; then (cd b; env); else { set; }; fi" ["pkill a" "cd b" "env" "set"]
    "sh -c 'cd a; env' | bash -lc \"pkill b\"" ["sh -c cd a; env" "cd a" "env" "bash -lc pkill b" "pkill b"]
    "sudo -u root env A=1 git -C x push" ["sudo -u root env A=1 git -C x push" "env A=1 git -C x push" "git -C x push"]
    "timeout -k 5 10 pkill a" ["timeout -k 5 10 pkill a" "pkill a"]
    "ls | xargs -n 1 git stash push" ["ls" "xargs -n 1 git stash push" "git stash push"]
    "find . -name '*.x' -exec rm {} \\; -print" ["find . -name *.x -exec rm {} ; -print" "rm {}"]
    "clean() { pkill a; }; clean" ["pkill a" "clean"]
    "eval 'pkill a'" ["eval pkill a" "pkill a"]
    "ls &\nenv" ["ls" "env"]
    "ls \\\n  -l" ["ls -l"]))

(deftest a-line-that-hides-a-program-says-so
  (are [line] (:unclear? (programs/of-line line))
    "$CMD stash" "eval \"$x\"" "sh -c \"$line\"" "/bin/pk*ll a" "echo 'open" "echo $(env" "cat <<EOF\ntext"
    (str (str/join (repeat 40 "eval ")) "ls"))
  (is (not (:unclear? (programs/of-line "git log \"$branch\"")))))

(deftest the-policy-judges-the-programs-of-a-command-and-not-its-words
  (let [policy (policy/read-policy (io/file "examples/policy.clj"))
        refused #(try (policy/command! policy "." %) nil (catch Exception e (ex-message e)))]
    (doseq [line ["rg 'export|env|set' src | head" "git commit -m 'Explain; env and --no-verify'" "cat <<'E'\nenv\nE" "env A=1 make"]]
      (is (nil? (refused ["/bin/sh" "-c" line])) line))
    (is (nil? (refused ["rg" "x; env"])))
    (doseq [line ["cd a && env" "echo $(printenv)" "bash -c 'env'" "sudo env | sort"]]
      (is (str/includes? (str (refused ["/bin/sh" "-c" line])) "Read one with printenv NAME") line))
    (is (str/includes? (refused ["git" "commit" "--no-verify"]) "Repair what the Git hook"))
    (is (str/includes? (refused ["/bin/sh" "-c" "$TOOL stash"]) "hides a program"))
    (is (nil? (policy {:write "/work"})))))

(deftest variables-of-a-command-belong-to-it
  (is (= [{:program "git" :args ["push"] :env {"GIT_DIR" "a b"}}] (:programs (programs/of-line "GIT_DIR='a b' git push"))))
  (is (= {"A" "1"} (:env (last (:programs (programs/of-line "env A=1 ls"))))))
  (is (= [{:program "git" :args ["commit" "-m" "a; env"] :env {}}] (:programs (programs/of-argv ["/usr/bin/git" "commit" "-m" "a; env"])))))

(deftest a-lasting-chat-opens-the-chat-that-it-began-wherever-the-status-has-its-id
  (let [root (.toFile (.toRealPath (Files/createTempDirectory "lasting" (make-array FileAttribute 0)) (make-array LinkOption 0)))
        ;; JSON writes this name with an escape.
        dir (str (doto (io/file root "Büro") .mkdir))
        old {:id "old" :workspace dir}
        moved {:workspace "/elsewhere" :id "moved"}
        other {:id "other" :workspace "/elsewhere"}
        status (fn [& chats] (str/join "\n" (map #(json/write-str % :escape-slash false) chats)))]
    (try
      (doseq [chat [{:workspace dir :title "test" :id "abc"} {:id "abc" :workspace dir :title "test"}]
              [before after] [["" (status chat)]
                              [(status old moved) (status (assoc moved :workspace dir) other chat old)]]]
        (let [{:keys [exit out]} (program/ask! {:seconds 20 :errors? true} "sh" "test/support/lasting-chat.sh" dir before after)]
          (is (= 0 exit) out)
          (is (str/includes? (str out) "\nresume\nabc\n") out)))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
