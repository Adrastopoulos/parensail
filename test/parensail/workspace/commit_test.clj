(ns parensail.workspace.commit-test
  "Two writers in one checkout: the chat, and somebody else who edits the files directly."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:private program "import a\nimport z\n\nfun one() = 1\n\nfun two() = 2\n\nfun three() = 3\n")

(defn- git! [dir & args]
  (let [{:keys [exit out err]} (apply sh (concat ["git" "-C" (str dir)] args))]
    (when-not (zero? exit) (throw (ex-info (str args err) {})))
    out))

(defn- with-checkout
  "Calls f with a repository that has App.kt, and a function that opens a chat in it."
  [f]
  (let [root (.toFile (.toRealPath (Files/createTempDirectory "commit" (make-array FileAttribute 0)) (make-array LinkOption 0)))
        repo (io/file root "work")
        open (atom [])]
    (try
      (git! root "init" "-q" "-b" "main" "--template=" (str repo))
      (doseq [[name value] {"user.name" "Test Sailor" "user.email" "sailor@example.org" "commit.gpgsign" "false" "core.hooksPath" ".hooks"}]
        (git! repo "config" name value))
      (spit (io/file repo "App.kt") program)
      (spit (io/file repo "notes.txt") "one\n")
      (git! repo "add" ".")
      (git! repo "commit" "-q" "-m" "First")
      (f repo (fn [options]
                (let [s (session/open-session (merge {:workspace (str repo) :state-dir (str (io/file root "state")) :model "m" :interactive? true
                                                      :event! identity :approve (constantly true)} options))
                      close! (delay ((:close! s)))]
                  (swap! open conj close!)
                  {:id (:id s) :prompt! (:prompt! s) :close! #(deref close!)
                   :cell (fn [form] (let [value (session/evaluate! s (if (string? form) form (pr-str form)))]
                                      (if-let [problem (:problem value)] problem (try (edn/read-string value) (catch Exception _ value)))))})))
      (finally
        (run! deref @open)
        (run! io/delete-file (reverse (file-seq root)))))))

(defn- edit! [repo path from to]
  (let [file (io/file repo path) text (slurp file)]
    (assert (str/includes? text from))
    (spit file (str/replace text from to))))

(defn- committed [repo path] (git! repo "show" (str "HEAD:" path)))

(deftest two-writers-and-a-formatter-in-one-file
  (with-checkout
    (fn [repo open]
      (let [{:keys [cell]} (open {})]
        (cell '(file/edit "App.kt" "fun two() = 2" "fun two() = call(first, second)"))
        (edit! repo "App.kt" "fun one() = 1" "fun one() = 100")
        (cell '(file/edit "App.kt" "import z" "import z\nimport m"))
        ;; The other one stages a file and runs a formatter, which sorts, wraps and indents everything.
        (spit (io/file repo "notes.txt") "one\nstaged\n")
        (git! repo "add" "notes.txt")
        (spit (io/file repo "notes.txt") "one\nstaged\nnot staged\n")
        (let [formatted (str "import a\nimport m\nimport z\n\nfun one() =\n    100\n\nfun two() =\n    call(\n        first,\n        second,\n    )\n\n"
                             "fun three() =\n    3\n")]
          (spit (io/file repo "App.kt") formatted)
          (is (= ["App.kt"] (:files (cell '(git/commit "Call it" {:body "Because."})))))
          (is (= (str "import a\nimport m\nimport z\n\nfun one() = 1\n\nfun two() =\n    call(\n        first,\n        second,\n    )\n\nfun three() = 3\n")
                 (committed repo "App.kt")))
          (is (= "Call it\n\nBecause.\n\n" (git! repo "log" "-1" "--format=%B")))
          (testing "nothing of the other one has changed"
            (is (= formatted (slurp (io/file repo "App.kt"))))
            (is (= "MM notes.txt\n" (git! repo "status" "--short" "notes.txt")))
            (is (= "one\nstaged\n" (git! repo "show" ":notes.txt")))
            (is (= "" (git! repo "diff" "--cached" "--" "App.kt"))))
          (is (str/includes? (cell '(git/commit "Again")) "Nothing to commit")))))))

(deftest what-nobody-can-assign-is-asked-and-not-committed
  (with-checkout
    (fn [repo open]
      (let [{:keys [cell]} (open {})]
        (cell '(file/edit "App.kt" "fun two() = 2" "fun two() = call(first, second)"))
        (cell '(file/write "mine.txt" "mine\n"))
        (edit! repo "App.kt" "first, second" "first, zweite")
        (let [refused (cell '(git/commit "Call it"))
              [_ id] (re-find #"\[\"App.kt\" \"(\w+)\"\]" refused)]
          (is (str/includes? refused "-fun two() = 2\n+fun two() = call(first, zweite)"))
          (is (= "First\n" (git! repo "log" "--format=%s")))
          (testing "a decision holds only for the text that was shown"
            (edit! repo "App.kt" "zweite" "dritte")
            (is (str/includes? (cell (list 'git/commit "Call it" {:take [["App.kt" id]]})) "has no part")))
          (is (= ["mine.txt"] (:files (cell (list 'git/commit "Add mine" {:leave ["App.kt"]})))))
          (is (= program (committed repo "App.kt")))
          (testing "a decision to leave something is not asked again"
            (is (str/includes? (cell '(git/commit "Rest")) "Nothing to commit")))
          (is (= ["App.kt"] (:files (cell '(git/commit "Rest" {:take ["App.kt"]})))))
          (is (= "" (git! repo "status" "--short"))))))))

(deftest what-a-program-of-the-chat-wrote-is-a-question-but-the-work-before-it-is-not
  (with-checkout
    (fn [repo open]
      (let [{:keys [cell]} (open {})]
        (spit (io/file repo "theirs.txt") "theirs\n")
        (.setLastModified (io/file repo "theirs.txt") (- (System/currentTimeMillis) 60000))
        (cell '(spit "by-spit.txt" "exact\n"))
        (cell '(sh! "echo made > generated.txt"))
        (cell '(io/copy "copied\n" (io/file "copied.txt")))
        (let [{:keys [yours undecided left-out]} (cell '(git/draft))]
          (is (= ["by-spit.txt"] (map :path yours)))
          (is (= ["copied.txt" "generated.txt"] (map :path undecided)))
          (is (= "changed while you ran \"echo made > generated.txt\"" (:why (second undecided))))
          (is (= ["theirs.txt"] (map :path left-out))))
        (is (= ["by-spit.txt" "copied.txt" "generated.txt"] (:files (cell '(git/commit "Add all" {:take ["gen*" "copied.txt"]})))))
        (is (= "?? theirs.txt\n" (git! repo "status" "--short")))))))

(deftest the-chat-knows-its-lines-after-a-restart-and-its-person-s-are-not-among-them
  (with-checkout
    (fn [repo open]
      (http/with-provider :openai-chat
        [(http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "1" :function {:name "repl" :arguments (json/write-str {:code "(file/edit \"App.kt\" \"two() = 2\" \"two() = 22\")"})}}]}
                               :finish_reason "tool_calls"}]} "[DONE]")
         (http/sse {:choices [{:delta {:content "Done."} :finish_reason "stop"}]} "[DONE]")]
        (fn [connection _]
          (let [options {:save? true :connection connection :context-windows {"m" 1000000}}
                {:keys [cell close! id prompt!]} (open options)]
            (prompt! "Change two")
            (binding [session/*lane* "person"] (cell '(file/edit "App.kt" "three() = 3" "three() = 33")))
            (close!)
            (is (= ["App.kt"] (:files ((:cell (open (assoc options :resume id))) '(git/commit "Two")))))
            (is (= (str/replace program "= 2" "= 22") (committed repo "App.kt")))
            (is (str/includes? (slurp (io/file repo "App.kt")) "= 33"))))))))

(deftest a-hook-can-refuse-and-sees-only-the-commit
  (with-checkout
    (fn [repo open]
      (doseq [[name script] {"pre-commit" "#!/bin/sh\ngit diff --cached --name-only > seen\n! git diff --cached | grep -q FORBIDDEN || { echo no such word; exit 1; }\n"
                             "commit-msg" "#!/bin/sh\necho 'Checked: yes' >> \"$1\"\n"}]
        (io/make-parents (io/file repo ".hooks" name))
        (spit (io/file repo ".hooks" name) script)
        (.setExecutable (io/file repo ".hooks" name) true))
      (git! repo "add" ".hooks")
      (git! repo "commit" "-q" "--no-verify" "-m" "Hooks")
      (let [{:keys [cell]} (open {})]
        (cell '(file/write "a.txt" "FORBIDDEN\n"))
        (spit (io/file repo "notes.txt") "theirs\n")
        (git! repo "add" "notes.txt")
        (is (str/includes? (cell '(git/commit "Bad" {:leave ["seen"]})) "No change matches"))
        (is (str/includes? (cell '(git/commit "Bad")) "no such word"))
        (is (= "a.txt\n" (slurp (io/file repo "seen"))))
        (cell '(file/write "a.txt" "fine\n"))
        (is (= ["a.txt"] (:files (cell '(git/commit "Good")))))
        (is (str/includes? (git! repo "log" "-1" "--format=%B") "Checked: yes"))
        (is (= "M  notes.txt\n" (git! repo "status" "--short" "notes.txt")))))))

(deftest a-commit-of-somebody-else-meanwhile-stays
  (with-checkout
    (fn [repo open]
      (let [{:keys [cell]} (open {})
            hook (io/file repo ".hooks" "pre-commit")]
        (cell '(file/edit "App.kt" "fun two() = 2" "fun two() = 22"))
        (io/make-parents hook)
        ;; Another one commits a change of the same file while the hooks run.
        (spit hook (str "#!/bin/sh\n[ -e .git/once ] && exit 0\ntouch .git/once\nunset GIT_INDEX_FILE\n"
                        "sed 's/fun three() = 3/fun three() = 33/' App.kt > .git/new && cat .git/new > App.kt\n"
                        "blob=$(git show HEAD:App.kt | sed 's/fun three() = 3/fun three() = 33/' | git hash-object -w --stdin)\n"
                        "git update-index --cacheinfo 100644,$blob,App.kt\n"
                        "git update-ref HEAD $(git commit-tree -p HEAD -m Theirs $(git write-tree))\n"))
        (.setExecutable hook true)
        (is (= ["App.kt"] (:files (cell '(git/commit "Ours" {:only ["App.kt"]})))))
        (is (= "Ours\nTheirs\nFirst\n" (git! repo "log" "--format=%s")))
        (is (= (-> program (str/replace "= 2" "= 22") (str/replace "= 3" "= 33")) (committed repo "App.kt")))
        (is (= "" (git! repo "status" "--short" "App.kt")))))))
