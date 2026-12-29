(ns parensail.agent.delegate-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.delegate :as delegate]
            [parensail.provider.http :as http]
            [parensail.repl.host :as repl]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; What a system says about a file that a sandbox does not have.
(def ^:private outside #"Operation not permitted|Read-only file system|No such file")

(defn- entry [job]
  {:model "offline" :task "Check results" :job job})

(defn- operation [jobs name options]
  (get-in (delegate/operations (merge {:event! (constantly nil)} options) jobs)
          [(str "agent/" name) :invoke]))

(defn- result [f]
  (deref f 5000 ::timeout))

(deftest stop-releases-active-slots-but-preserves-finished-reports
  (let [gate (promise)
        active (vec (repeatedly 3 #(future @gate)))
        report (future "Found a discrepancy.")
        jobs (atom (zipmap ["a" "b" "c" "done"] (map entry (conj active report))))
        other (atom {"independent" (entry (future @gate))})
        spawn (operation jobs "spawn" {:approve (constantly false) :agents {:limit 4}})
        request {"model" "offline" "task" "Inspect"}]
    (try
      (is (= "Found a discrepancy." (result report)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"limit 4\)" (spawn request)))
      (delegate/cancel! jobs)
      (delegate/cancel! jobs)
      (is (every? future-cancelled? active))
      (is (= ["done"] (keys @jobs)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"declined" (spawn request)))
      (is (= "Found a discrepancy." ((operation jobs "await" {}) "done")))
      (is (empty? @jobs))
      (deliver gate "Other session")
      (is (= "Other session" ((operation other "await" {}) "independent")))
      (finally (deliver gate nil)))))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- git! [dir & args]
  (let [{:keys [exit out err]} (apply sh "git" "-C" (str dir) "-c" "core.hooksPath=/dev/null" args)]
    (when-not (zero? exit) (throw (ex-info err {})))
    (str/trim out)))

(defn- with-repository [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "agents" (make-array FileAttribute 0))))
        repo (doto (io/file root "work") .mkdir)]
    (try
      (git! root "init" "-q" "-b" "main" "--template=" (str repo))
      (doseq [[k v] {"user.name" "Test" "user.email" "test@example.org" "commit.gpgsign" "false"}] (git! repo "config" k v))
      (spit (io/file repo "file") "one\n")
      (git! repo "add" "file")
      (git! repo "commit" "-q" "-m" "First")
      (f root repo)
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- state [repo] (io/file (.getParentFile (io/file repo)) "state"))

(defn- open [repo connection options]
  (session/open-session (merge {:workspace (str repo) :connection connection :model "main-model" :agents true :commands true
                                :state-dir (str (state repo))
                                :interactive? true :event! identity :approve (constantly true)} options)))

(deftest a-writer-commits-on-its-own-branch-and-the-main-agent-merges-it
  (with-repository
    (fn [root repo]
      (http/with-provider :openai-chat
        [(cell "(def r (agent/await (agent/spawn {:task \"Add a second file.\" :write true}))) r")
         (cell "(file/write \"second\" \"two\\n\") (spit \"../escaped\" \"x\")")
         (cell "(host/run \"/usr/bin/true\")")
         (cell "(:out (project/run \"/bin/sh\" \"-c\" \"git add second && git commit -q -m Second && echo left > rest && git status --short\"))")
         (answer "Added second. rest is open.")
         (cell "(:exit (sh (str \"git merge -q --no-edit \" (:branch r))))")
         (answer "Merged.")]
        (fn [connection requests]
          (let [s (open repo connection {})]
            (try
              ((:prompt! s) "Delegate it.")
              (let [sent (map :body @requests)
                    child (second sent)
                    result (:content (peek (:messages (nth sent 5))))]
                (is (= ["main-model" "Add a second file."] [(:model child) (:content (peek (:messages child)))]))
                (is (re-find #"on the branch parensail/[0-9a-f]{8}" (:content (first (:messages child)))))
                (is (str/includes? result "Added second. rest is open."))
                (is (re-find #":commits \[\"[0-9a-f]+ Second\" \"[0-9a-f]+ Save unfinished work of an agent\"\]" result))
                (testing "the writer reaches neither its parent directory nor the host"
                  (is (re-find outside (:content (peek (:messages (nth sent 2))))))
                  (is (str/includes? (:content (peek (:messages (nth sent 3)))) "No such namespace: host"))))
              (is (= ["two\n" "left\n"] (map #(slurp (io/file repo %)) ["second" "rest"])))
              (is (= 1 (count (str/split-lines (git! repo "worktree" "list")))))
              (is (= "* main" (git! repo "branch")))
              (is (= #{"work" "state"} (set (.list root))))
              (is (empty? (.list (io/file (state repo) "worktrees"))))
              (finally ((:close! s))))))))))

(deftest a-writer-that-fails-keeps-its-commits-and-reports-why
  (with-repository
    (fn [_ repo]
      (http/with-provider :openai-chat
        [(cell "(agent/await (agent/spawn {:task \"Change it.\" :write true}))")
         (cell "(file/write \"half\" \"x\")")
         (http/respond 400 {} "{\"error\":{\"message\":\"model gone\"}}")
         (answer "It failed.")]
        (fn [connection requests]
          (let [s (open repo connection {})]
            (try
              ((:prompt! s) "Delegate it.")
              (is (re-find #"The agent failed: .*model gone" (:content (peek (get-in @requests [3 :body :messages])))))
              (is (= "Save unfinished work of an agent" (git! repo "log" "-1" "--format=%s" (str "--branches=parensail/*"))))
              (finally ((:close! s))))))))))

(defn- delegated
  "Runs one writer with these cells and returns the text that the main agent got."
  [repo cells]
  (http/with-provider :openai-chat
    (concat [(cell "(agent/await (agent/spawn {:task \"Change it.\" :write true}))")] cells [(answer "Writer done.") (answer "Done.")])
    (fn [connection requests]
      (let [s (open repo connection {})]
        (try
          ((:prompt! s) "Delegate it.")
          (:content (peek (:messages (:body (peek @requests)))))
          (finally ((:close! s))))))))

(defn- run-line [line] (cell (format "(project/run \"/bin/sh\" \"-c\" %s)" (pr-str line))))

(deftest a-writer-never-loses-work-that-its-branch-does-not-have
  (testing "Git refuses the commit"
    (with-repository
      (fn [_ repo]
        (doseq [[k v] {"commit.gpgsign" "true" "gpg.format" "openpgp"}] (git! repo "config" k v))
        (let [result (delegated repo [(cell "(file/write \"new\" \"kept\\n\")")])
              dir (second (re-find #":worktree \"([^\"]+)\"" result))
              settings {:state-dir (str (state repo))}
              record (io/file dir "../agent.edn")]
          (is (re-find #":uncommitted \"[^\"]*sign" result))
          (is (= "kept\n" (slurp (io/file dir "new"))))
          (testing "and a later start tells where it is, until the person removes it"
            (is (empty? (delegate/leftovers settings (str repo))) "This process still runs.")
            (spit record (str/replace (slurp record) #":started \"[^\"]+\"" ":started \"earlier\""))
            (is (empty? (delegate/leftovers settings "/other")))
            (is (str/includes? (first (delegate/leftovers settings (str repo))) dir))
            (git! repo "worktree" "remove" "--force" dir)
            (is (empty? (delegate/leftovers settings (str repo))))
            (is (empty? (.list (io/file (state repo) "worktrees")))))))))
  (testing "a commit on a detached HEAD, and then one on each side"
    (with-repository
      (fn [_ repo]
        (is (re-find #":commits \[\"[0-9a-f]+ Loose\"\]" (delegated repo [(run-line "git switch -q --detach && echo x > a && git add a && git commit -q -m Loose")])))
        (let [result (delegated repo [(run-line (str "b=$(git branch --show-current) && echo x > a && git add a && git commit -q -m Named"
                                                     " && git switch -q --detach HEAD~1 && echo y > b && git add b && git commit -q -m Loose"))])]
          (is (re-find #"Named" result))
          (is (re-find #":also \[\{:branch \"parensail/[0-9a-f]{8}-2\", :commits \[\"[0-9a-f]+ Loose\"\]" result))))))
  (testing "a commit that the writer left before it went back to its branch, but not one that it amended"
    (with-repository
      (fn [_ repo]
        (let [result (delegated repo [(run-line (str "git switch -q --detach && echo x > a && git add a && git commit -q -m Loos && git commit -q --amend -m Loose"
                                                     " && git switch -q - && git switch -q -c topic && echo y > b && git add b && git commit -q -m Topic && git switch -q -"))])]
          (is (re-find #":commits \[\"[0-9a-f]+ Loose\"\]" result))
          (is (re-find #":also \[\{:branch \"topic\", :commits \[\"[0-9a-f]+ Topic\"\]" result))
          (is (not (re-find #"Loos\"" result)))))))
  (testing "the branches of the person stay, and their commits are not the writer's"
    (with-repository
      (fn [_ repo]
        (git! repo "switch" "-q" "-c" "feature")
        (spit (io/file repo "own") "x")
        (git! repo "add" "own")
        (git! repo "commit" "-q" "-m" "Own")
        (git! repo "switch" "-q" "main")
        (let [feature (git! repo "rev-parse" "feature")]
          (is (str/includes? (delegated repo [(run-line "git switch -q --detach feature")]) ":branch nil"))
          (is (re-find #":branch \"parensail/[0-9a-f]{8}\", :commits \[\"[0-9a-f]+ Save unfinished work of an agent\"\]"
                       (delegated repo [(run-line "git switch -q feature && echo y > new")])))
          (is (= feature (git! repo "rev-parse" "feature")))))))
  (testing "a writer that changed nothing leaves nothing"
    (with-repository
      (fn [_ repo]
        (is (str/includes? (delegated repo []) ":branch nil"))
        (is (= "* main" (git! repo "branch")))))))

(deftest closing-the-session-saves-what-a-running-writer-has
  (with-repository
    (fn [_ repo]
      (let [events (atom [])]
        (http/with-provider :openai-chat
          (repeat (fn [exchange]
                    ;; Both agents ask at the same time.
                    (let [{:keys [role content]} (peek (get-in http/*request* [:body :messages]))]
                      ((cond (= "tool" role) (answer "Started.")
                             (str/starts-with? content "Change it.") (cell "(do (file/write \"half\" \"kept\\n\") (Thread/sleep 60000))")
                             :else (cell "(agent/spawn {:task \"Change it.\" :write true})"))
                       exchange))))
          (fn [connection _]
            (let [s (open repo connection {:event! #(swap! events conj %)})]
              ((:prompt! s) "Delegate it.")
              (is (loop [n 100]
                    (or (some #(.exists (io/file (second (re-find #"^worktree (.*)" %)) "half"))
                              (filter #(str/starts-with? % "worktree ") (str/split-lines (git! repo "worktree" "list" "--porcelain"))))
                        (when (pos? n) (Thread/sleep 100) (recur (dec n))))))
              ((:close! s))
              (is (= 1 (count (filter #(re-find #"^Agent [0-9a-f]{8} · not merged: 1 commit on parensail/[0-9a-f]{8}$" (str (:text %))) @events))))
              (is (= 1 (count (str/split-lines (git! repo "worktree" "list")))))
              (is (= "kept" (git! repo "show" (str (str/trim (git! repo "branch" "--list" "parensail/*" "--format=%(refname:short)")) ":half")))))))))))

(deftest the-agent-can-work-in-another-worktree-after-the-person-allows-it
  (with-repository
    (fn [root repo]
      (let [linked (io/file root "linked")
            other (doto (io/file root "other") .mkdir)
            asked (atom [])
            s (open repo nil {:connection nil :agents false :approve (fn [action] (swap! asked conj action) (if (:same-project? action) :wide false))})
            cell #(try (repl/text (session/evaluate! s %)) (catch Exception e (ex-message e)))
            path (pr-str (str linked))]
        (try
          (git! repo "worktree" "add" "-q" "-b" "topic" (str linked))
          (is (re-find outside (cell (format "(spit (str %s \"/new\") \"x\")" path))))
          (is (str/includes? (cell (format "(project/add-dir %s)" path)) ":added true"))
          (cell (format "(file/write (str %s \"/new\") \"x\\n\")" path))
          (cell (format "(file/edit (str %s \"/new\") \"x\" \"y\")" path))
          (is (= "0" (cell (format "(:exit (project/run \"/bin/sh\" \"-c\" \"git add new && git commit -q -m New\" {:dir %s}))" path))))
          (is (= ["New" "First"] [(git! linked "log" "-1" "--format=%s") (git! repo "log" "-1" "--format=%s")]))
          (is (= "y\n" (slurp (io/file linked "new"))))
          (is (re-find #"declined" (cell (format "(project/add-dir %s)" (pr-str (str other))))))
          (is (re-find #"expose your home" (cell (format "(project/add-dir %s)" (pr-str (System/getProperty "user.home"))))))
          (is (= [true false] (map :same-project? @asked)))
          (finally ((:close! s))))))))

(deftest approval-that-outlives-stop-cannot-launch-a-review
  (let [jobs (atom {})
        asked (promise)
        answer (promise)
        spawn (operation jobs "spawn" {:approve (fn [_] (deliver asked true) @answer)})
        caller (future
                 (try (spawn {"model" "offline" "task" "Inspect"})
                      (catch clojure.lang.ExceptionInfo e (:cancelled (ex-data e)))))]
    (try
      (when (is (= true (result asked)))
        (delegate/cancel! jobs)
        (deliver answer true)
        (is (= true (result caller)))
        (is (empty? @jobs)))
      (finally (deliver answer false) (delegate/cancel! jobs)))))

(deftest stop-during-await-is-a-handled-cancellation
  (let [gate (promise)
        started (promise)
        interrupted (promise)
        job (future
              (try
                (deliver started true)
                @gate
                (catch InterruptedException _ (deliver interrupted true))))
        jobs (atom {"running" (entry job)})
        collect (operation jobs "await" {:event! (fn [_] (delegate/cancel! jobs))})]
    (try
      (is (= true (result started)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cancelled" (collect "running")))
      (is (= true (result interrupted)))
      (is (future-cancelled? job))
      (is (empty? @jobs))
      (finally (deliver gate nil)))))

(deftest interrupted-wait-does-not-discard-a-finished-report
  (let [report (future "Evidence")
        jobs (atom {"ready" (entry report)})
        collect (operation jobs "await" {:event! (fn [_] (throw (InterruptedException.)))})]
    (is (= "Evidence" (result report)))
    (is (thrown? InterruptedException (collect "ready")))
    (is (= "Evidence" ((operation jobs "await" {}) "ready")))))
