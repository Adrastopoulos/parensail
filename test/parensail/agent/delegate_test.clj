(ns parensail.agent.delegate-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.delegate :as delegate]
            [parensail.agent.jobs :as jobs]
            [parensail.commands.session.status :as status]
            [support.pictures :refer [base64 picture]]
            [parensail.agent.worktree :as worktree]
            [parensail.provider :as provider]
            [support.http :as http]
            [parensail.repl.host :as repl]
            [parensail.session.activity :as activity]
            [parensail.session.history :as history]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; What a system says about a file that a sandbox does not have.
(def ^:private outside #"Operation not permitted|Read-only file system|No such file")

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

(deftest the-tokens-of-helpers-count-apart-and-stay-with-the-chat
  (with-repository
    (fn [_ repo]
      (let [usage {:choices [] :usage {:prompt_tokens 1000 :completion_tokens 10}}
            helper-answer (http/sse {:choices [{:delta {:content "Read."} :finish_reason "stop"}]} usage "[DONE]")]
        (http/with-provider :openai-chat [(cell "(agent/await (agent/spawn {:task \"Read it.\" :model \"claude-opus-5-6\"}))") helper-answer (answer "Done.")]
          (fn [connection _]
            (let [s (open repo connection {:save? true :prices {"claude-opus-5-6" {:input 4 :output 20}}})
                  helpers #(:helpers (activity/snapshot (:meter %)))
                  spent {:requests 1 :reports 1 :input 1000 :output 10 :cost 4200 :priced 1}]
              (try ((:prompt! s) "Ask a helper.")
                   (is (= spent (helpers s)))
                   (is (nil? (:input (activity/snapshot (:meter s)))))
                   (finally ((:close! s))))
              (let [again (open repo connection {:save? true :resume (:id s)})]
                (try (is (= spent (helpers again)))
                     (finally ((:close! again))))))))))))

(deftest helpers-that-fail-or-report-nothing-count-as-requests
  (with-repository
    (fn [_ repo]
      (let [spawn (cell "(agent/await (agent/spawn {:task \"Read it.\"}))")
            reported (http/sse {:choices [{:delta {:content "Read."} :finish_reason "stop"}]}
                               {:choices [] :usage {:prompt_tokens 1000 :completion_tokens 10}} "[DONE]")]
        (http/with-provider :openai-chat [spawn reported (answer "Done.")
                                          spawn (http/respond 503 {} "") (answer "It failed.")
                                          spawn (answer "Read.") (answer "Done.")]
          (fn [connection _]
            (let [s (open repo connection {:save? true :prices {"main-model" {:input 4 :output 20}}})
                  helpers #(:helpers (activity/snapshot (:meter %)))
                  shown #(:spent ((:run status/command) {:session % :direct? true :bench {:workspace! (constantly nil)}}))
                  spent {:requests 1 :reports 1 :input 1000 :output 10 :cost 4200 :priced 1}]
              (try ((:prompt! s) "Ask a helper.")
                   (is (= spent (helpers s)))
                   (is (= "Helper agents and questions: 1k input · 10 output · $0.00" (shown s)))
                   ((:prompt! s) "Ask one that fails.")
                   (is (= (assoc spent :requests 2) (helpers s)))
                   ((:prompt! s) "Ask one that reports no usage.")
                   (is (= (assoc spent :requests 3) (helpers s)))
                   (is (= "Helper agents and questions: 1k input · 10 output, for 1 of 3 calls · $0.00, for 1 of 3 calls" (shown s)))
                   (is (= 6 (:requests (activity/snapshot (:meter s)))) "the requests of the chat itself stay apart")
                   (finally ((:close! s))))
              (let [again (open repo connection {:save? true :resume (:id s)})]
                (try (is (= (assoc spent :requests 3) (helpers again)))
                     (finally ((:close! again))))))))))))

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

(deftest a-cell-observer-gets-the-writers-own-session-and-worktree
  (with-repository
    (fn [_ repo]
      (http/with-provider :openai-chat
        [(cell "(agent/await (agent/spawn {:task \"Write.\" :model \"writer\" :effort \"low\" :write true}))")
         (cell "(file/write \"second\" \"two\")") (cell "(sh \"echo failed >&2; exit 3\")") (answer "Written.") (answer "Done.")]
        (fn [connection _]
          (let [seen (atom [])
                on-cell (fn [{:keys [agent? workspace] :as cell}]
                          (when agent?
                            (fn [outcome] (swap! seen conj [cell outcome (slurp (io/file workspace "second"))]))))
                s (open repo connection {:save? true :hooks {:on-cell on-cell}})]
            (try
              ((:prompt! s) "Delegate.")
              (let [[{:keys [session agent-id agent-session workspace model effort]}] (first @seen)]
                (is (= [[:succeeded "two"] [:failed "two"]] (map rest @seen)))
                (is (= (:id s) session))
                (is (and agent-session (not= session agent-session) (= agent-session (get-in @(:jobs s) [agent-id :transcript]))))
                (is (= ["writer" "low"] [model effort]))
                (is (not= (str repo) workspace)))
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
            (is (empty? (worktree/leftovers settings (str repo))) "This process still runs.")
            (spit record (str/replace (slurp record) #":started \"[^\"]+\"" ":started \"earlier\""))
            (is (empty? (worktree/leftovers settings "/other")))
            (is (str/includes? (first (worktree/leftovers settings (str repo))) dir))
            (git! repo "worktree" "remove" "--force" dir)
            (is (empty? (worktree/leftovers settings (str repo))))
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
            s (open repo nil {:connection nil :agents false :approve (fn [action] (swap! asked conj action) (if (:same-project? action) :session false))})
            cell #(try (repl/text (session/evaluate! s %)) (catch Exception e (ex-message e)))
            path (pr-str (str linked))]
        (try
          (git! repo "worktree" "add" "-q" "-b" "topic" (str linked))
          (is (re-find outside (cell (format "(spit (str %s \"/new\") \"x\")" path))))
          (cell "(def note (str (System/getenv \"TMPDIR\") \"/note\"))")
          (cell "(spit note \"kept\")")
          (is (str/includes? (cell (format "(project/add-dir %s)" path)) ":added true"))
          (is (= "nil" (cell "(resolve 'note)")) "The REPL is a new one.")
          (is (= "\"kept\"" (cell "(slurp (str (System/getenv \"TMPDIR\") \"/note\"))")) "Its temporary files are not.")
          (cell (format "(file/write (str %s \"/new\") \"x\\n\")" path))
          (cell (format "(file/edit (str %s \"/new\") \"x\" \"y\")" path))
          (is (= "0" (cell (format "(:exit (project/run \"/bin/sh\" \"-c\" \"git add new && git commit -q -m New\" {:dir %s}))" path))))
          (is (= ["New" "First"] [(git! linked "log" "-1" "--format=%s") (git! repo "log" "-1" "--format=%s")]))
          (is (= "y\n" (slurp (io/file linked "new"))))
          (is (re-find #"declined" (cell (format "(project/add-dir %s)" (pr-str (str other))))))
          (is (re-find #"expose your home" (cell (format "(project/add-dir %s)" (pr-str (System/getProperty "user.home"))))))
          (is (= [true false] (map :same-project? @asked)))
          (finally ((:close! s))))))))

;; Agents that work at the same time

(defn- said [body role] (vec (keep #(when (= role (:role %)) (:content %)) (:messages body))))

(defn- script
  "A model for several agents. agents maps the start of a first prompt to a function
  from the number of tool results so far, and the last message, to a reply."
  [agents]
  (fn [exchange]
    (let [{:keys [body]} http/*request*
          [prompt] (said body "user")
          reply (some (fn [[start f]] (when (str/starts-with? prompt start) f)) agents)]
      ((reply (count (said body "tool")) (:content (peek (:messages body)))) exchange))))

(defn- in-chat
  "Calls f with an open session, a function that evaluates code in it, and the events.
  :retry-waits of the options lets a failed request go out again."
  [repo agents {:keys [retry-waits] :or {retry-waits []} :as options} f]
  (http/with-provider :openai-chat (repeat (script agents))
    (fn [connection requests]
      (let [events (atom [])
            s (open repo (assoc connection :retry-waits retry-waits) (merge {:save? true :event! #(swap! events conj %)} (dissoc options :retry-waits)))]
        (try (f s #(read-string (repl/text (session/evaluate! s %))) requests events)
             (finally ((:close! s))))))))

(defn- eventually [f]
  (loop [n 200] (or (f) (when (pos? n) (Thread/sleep 50) (recur (dec n))))))

(deftest one-of-two-agents-asks-back-and-the-other-reports-first
  (with-repository
    (fn [_ repo]
      (in-chat repo {"Count" (fn [_ _] (answer "Three files."))
                     "Choose" (fn [n text] (cond (zero? n) (cell "(agent/ask \"Red or blue?\")")
                                                 (= "Blue." text) (answer "Painted blue.")
                                                 :else (answer "Unexpected.")))}
               {}
               (fn [_ run requests _]
                 (run "(def counter (agent/spawn {:task \"Count the files\"}))  1")
                 (is (= {:report "Three files."} (dissoc (run "(agent/await)") :id)))
                 (run "(def chooser (agent/spawn {:task \"Choose a color\"})) 1")
                 (is (= {:question "Red or blue?"} (run "(agent/await chooser)")))
                 (is (= [:finished :asking] (run "(mapv (comp keyword :state) (agent/list))")))
                 (run "(agent/send chooser \"Blue.\")")
                 (is (= {:report "Painted blue."} (dissoc (run "(agent/await counter chooser)") :id)))
                 (testing "the second turn has the whole transcript"
                   (is (= ["Choose a color" "Blue."] (said (:body (peek @requests)) "user"))))
                 (is (= "Painted blue." (:content (last (:messages {:messages (run "(agent/read chooser)")}))))))))))

(deftest an-agent-whose-provider-fails-tells-why-it-waits-and-goes-on
  (with-repository
    (fn [_ repo]
      (let [up? (atom false)
            titled (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :function {:name "repl" :arguments (json/write-str {:title "Count files" :code "1"})}}]}
                                         :finish_reason "tool_calls"}]} "[DONE]")]
        ;; The first server error already counts as one that lasts.
        (with-redefs [provider/doubt-ms 0]
          (in-chat repo {"Find" (fn [n _]
                                  (cond (zero? n) titled
                                        (not @up?) (http/respond 529 {} "{\"error\":{\"message\":\"Overloaded\"}}")
                                        (= 1 n) (cell "(while (not (.exists (io/file \"go\"))) (Thread/sleep 10))")
                                        :else (answer "Found it.")))}
                   {:retry-waits [0.05]}
                   (fn [{:keys [background jobs]} run requests events]
                     (let [id (run "(def a (agent/spawn {:task \"Find the bug\"})) a")
                           doing #(:doing (first (run "(agent/list)")))
                           told (fn [pattern] (filter #(and (= :notice (:type %)) (str/includes? (:text %) id) (re-find pattern (:text %))) @events))]
                       (is (eventually #(< 5 (count @requests))))
                       (is (re-find #"HTTP 529: Overloaded" (str (doing))))
                       (is (re-find #"HTTP 529: Overloaded" (str (:progress (jobs/result background id nil false)))))
                       (is (= :running (get-in @jobs [id :state])))
                       (testing "the person hears once of the failure and once that it may last, and the main model of nothing"
                         (is (= [1 1] (map (comp count told) [#"Overloaded" #"may be permanent"])))
                         (is (empty? (told #"Esc")) "That key stops only the main agent.")
                         (is (empty? (told #"stop-job")) "Only the console offers job controls.")
                         (is (not (jobs/news? background)))
                         (is (empty? (filter (comp #{:retry :usage :job-ready} :type) @events))))
                       (reset! up? true)
                       (is (eventually #(= "Count files" (doing))) "The reason goes away while the agent still works.")
                       (is (= :running (get-in @jobs [id :state])))
                       (spit (io/file repo "go") "")
                       (is (= "Found it." (run "(agent/await a)")))
                       (is (= [1 1] (map (comp count told) [#"Overloaded" #"may be permanent"])))))))))))

(deftest a-correction-reaches-an-agent-between-two-steps
  (with-repository
    (fn [_ repo]
      (in-chat repo {"Work" (fn [n _] (if (zero? n) (cell "(while (not (.exists (io/file \"go\"))) (Thread/sleep 10))") (answer "Done.")))} {}
               (fn [_ run requests _]
                 (run "(def a (agent/spawn {:task \"Work\"})) 1")
                 (is (eventually #(= 1 (count @requests))))
                 (run "(agent/send a \"Only the tests.\")")
                 (spit (io/file repo "go") "")
                 (is (= "Done." (run "(agent/await a)")))
                 (is (= ["Work" "Only the tests."] (said (:body (peek @requests)) "user"))))))))

(deftest a-stopped-agent-frees-its-place-and-can-go-on
  (with-repository
    (fn [_ repo]
      (in-chat repo {"Wait" (fn [_ text] (if (= "Go on." text) (answer "Finished.") (cell "(Thread/sleep 60000)")))} {:agents {:limit 1}}
               (fn [{:keys [jobs] :as s} run requests _]
                 (run "(def a (agent/spawn {:task \"Wait\"})) 1")
                 (is (eventually #(= 1 (count @requests))))
                 (is (re-find #"which is the limit" (repl/text (session/evaluate! s "(agent/spawn {:task \"Wait\"})"))))
                 (delegate/cancel! jobs)
                 (is (eventually #(= [:stopped] (map :state (vals @jobs)))) (pr-str (map (juxt :state :error) (vals @jobs))))
                 (run "(agent/send a \"Go on.\")")
                 (is (= "Finished." (run "(agent/await a)"))))))))

(deftest a-writer-goes-on-with-its-own-branch
  (with-repository
    (fn [_ repo]
      (in-chat repo {"Write" (fn [n text]
                               (cond (= 0 n) (cell "(file/write \"one\" \"1\\n\")")
                                     (= "Now two." text) (cell "(file/write \"two\" (str (slurp \"one\") \"2\\n\"))")
                                     :else (answer "Written.")))} {}
               (fn [_ run _ _]
                 (run "(def a (agent/spawn {:task \"Write\" :write true})) 1")
                 (let [{:keys [branch commits]} (run "(agent/await a)")]
                   (is (= 1 (count commits)))
                   (run "(agent/send a \"Now two.\")")
                   (let [again (run "(agent/await a)")]
                     (is (= [branch 1] [(:branch again) (count (:commits again))]) "Only the new commit is news.")
                     (is (= "1\n2" (git! repo "show" (str branch ":two")))))
                   (testing "a turn without changes keeps the branch"
                     (run "(agent/send a \"Anything else?\")")
                     (is (nil? (:branch (run "(agent/await a)"))))
                     (is (= "1\n2" (git! repo "show" (str branch ":two")))))))))))

(deftest an-agent-goes-on-after-a-crash-with-what-it-had
  (with-repository
    (fn [root repo]
      (let [go (promise)
            after (str (io/file root "after"))]
        (in-chat repo {"Look" (fn [n text]
                                (cond (= 0 n) (cell "(+ 4000 711)")
                                      (str/includes? text "Parensail ended while you worked") (answer "Checked and finished.")
                                      :else (do @go (answer "Too late."))))} {}
                 (fn [{:keys [id settings] :as s} run requests _]
                   (history/save! (:store s) (assoc @(:state s) :pending "Delegate it"))
                   (run "(def a (agent/spawn {:task \"Look\"})) 1")
                   (is (eventually #(= 2 (count @requests))))
                   ;; What the disk has at this moment is what a crash leaves.
                   (sh "cp" "-R" (str (state repo)) after)
                   (deliver go true)
                   (is (= "Too late." (run "(agent/await a)")))
                   (let [again (session/open-session (assoc settings :state-dir after :resume id))]
                     (try
                       (is (eventually #(= ["Checked and finished."] (map :report (vals @(:jobs again))))))
                       (is (str/includes? (pr-str (:body (peek @requests))) "4711"))
                       (testing "the report reaches the model, also if that process dies before it could tell"
                         (is (eventually #(jobs/news? (:background again))))
                         (sh "cp" "-R" after (str after "2"))
                         (let [third (session/open-session (assoc settings :state-dir (str after "2") :resume id))]
                           (try (is (str/includes? (jobs/news! (:background third)) "Checked and finished."))
                                ((:heard! third))
                                (is (:collected? (first (vals @(:jobs third)))))
                                (finally ((:close! third))))))
                       (finally ((:close! again)))))))))))

(deftest an-agent-gets-only-the-rights-that-the-main-agent-has-and-gives
  (with-repository
    (fn [_ repo]
      (let [asked (atom [])]
        (in-chat repo {"Look" (fn [n text] (if (zero? n) (cell "[(some? (find-ns 'web)) (some? (find-ns 'mcp)) (:exit (host/run \"/usr/bin/true\"))]") (answer text)))}
                 {:web true :approve (fn [action] (swap! asked conj [(:agent-id (meta action)) (keys action)]) true)}
                 (fn [s run _ _]
                   (is (= "[false false 0]" (run "(agent/await (agent/spawn {:task \"Look\" :host true}))")))
                   (is (some (fn [[id action]] (and id (some #{:outside-sandbox} action))) @asked) "The person sees which agent asks.")
                   (is (re-find #"no MCP server linear" (repl/text (session/evaluate! s "(agent/spawn {:task \"Look\" :mcp [\"linear\"]})"))))))))))

(deftest a-writer-can-use-the-servers-that-it-was-given-on-its-own-files
  (with-repository
    (fn [_ repo]
      (let [java (str (System/getProperty "java.home") "/bin/java")
            servers {:given {:command java :args ["-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "support.mcp-server"]}
                     :kept {:command java :args []}}
            fake {:fake {:command [(.getCanonicalPath (io/file "test/support/language_server.py"))] :extensions ["fake"]}}]
        (in-chat repo {"Look" (fn [n text]
                                (case (int n)
                                  0 (cell "[(mcp/servers) (count (mcp/tools \"given\"))]")
                                  1 (cell "(do (file/write \"new.fake\" \"save\\n\") (mapv :path (:items (code/references \"new.fake\" 1 \"save\"))))")
                                  (answer text)))}
                 {:mcp servers :language-servers fake}
                 (fn [_ run requests _]
                   (let [{:keys [report commits]} (run "(agent/await (agent/spawn {:task \"Look\" :write true :mcp [\"given\"] :code true}))")]
                     (is (= "[\"new.fake\"]" report))
                     (is (= 1 (count commits))))
                   (is (some #(= "[[\"given\"] 2]" (:content (peek (:messages (:body %))))) @requests))))))))

(defn- image-count [{:keys [body]}] (count (re-seq #"data:image/png;base64" (pr-str (:messages body)))))

(deftest an-agent-sees-images-of-files-and-servers-also-in-its-next-turn
  (with-repository
    (fn [_ repo]
      (with-open [out (io/output-stream (io/file repo "red.png"))] (.write out (picture "png" 20 10 0xff0000)))
      (let [drawn (base64 (picture "png" 4 4 0xff))]
        (in-chat repo {"Look" (fn [n _]
                                (case (int n)
                                  0 (cell "(file/image \"red.png\")")
                                  1 (cell (format "(mcp/call \"given\" \"picture\" {:png \"%s\"})" drawn))
                                  (answer "Seen.")))}
                 {:mcp {:given {:command (str (System/getProperty "java.home") "/bin/java")
                                :args ["-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "support.mcp-server"]}}}
                 (fn [s run requests _]
                   (run "(def a (agent/spawn {:task \"Look\" :mcp [\"given\"]})) 1")
                   (is (= "Seen." (run "(agent/await a)")))
                   (is (= [0 1 2] (map image-count @requests)))
                   (run "(agent/send a \"Look again\")")
                   (run "(agent/await a)")
                   (is (= 2 (image-count (peek @requests))) "Its saved transcript has the images.")
                   (is (empty? @(:own (:images s))) "The main conversation does not get them.")))))))

(deftest leaving-does-not-wait-for-a-hook-that-never-ends-and-the-work-stays
  (with-repository
    (fn [_ repo]
      (let [events (atom [])
            table (jobs/open identity)
            go (promise)
            roster (atom {"slow" {:id "slow" :state :asking :write? true :place {:dir "/work/slow" :branch "parensail/slow"}}})]
        (with-redefs [worktree/save! (fn [& _] @go)]
          (try (let [start (System/nanoTime)]
                 (delegate/settle! {:roster roster :workspace (str repo) :background table :event! #(swap! events conj (:text %))}
                                   (+ (System/currentTimeMillis) 200))
                 (is (< (- (System/nanoTime) start) 20000000000))
                 (is (= ["Agent slow did not finish saving. Its work is in /work/slow"] @events))
                 (is (some? (get-in @roster ["slow" :place]))))
               (finally (deliver go nil))))))))
