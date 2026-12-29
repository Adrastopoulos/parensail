(ns parensail.session.memory-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.attachment :as attachment]
            [parensail.emulator :refer [await!]]
            [parensail.workspace.git :as git]
            [parensail.protocol.mcp :as mcp]
            [parensail.session.memory.facts :as facts]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-project [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "memory" (make-array FileAttribute 0))))
        work (doto (io/file root "work") .mkdir)]
    (try (f root {:workspace (str work) :state-dir (str (io/file root "state"))})
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- save! [store text & [options]] (:id (facts/save! store "s1" text (or options {}))))

(deftest a-later-session-gets-matching-facts-once-and-is-told-when-one-changes
  (with-project
    (fn [_ settings]
      (let [file (io/file (:workspace settings) "build.clj")
            _ (spit file "one")
            first-session (facts/open settings "/p")
            tests (save! first-session "Run the integration tests with ./gate --slow." {"sources" ["build.clj:12-14" "the user said so"]})
            _ (save! first-session "Deploys go through Argo CD.")
            _ (save! first-session "The user prefers short answers." {"scope" "global" "always" true})
            later (facts/open settings "/p")
            {:keys [text] n :count} (facts/recall! later "Why do the integration tests fail?")]
        (is (= 2 n))
        (is (str/includes? text (str "[" tests "] Run the integration tests with ./gate --slow.")))
        (is (str/includes? text "prefers short answers"))
        (is (not (str/includes? text "Argo")))
        (is (nil? (facts/recall! later "Run those integration tests again")))
        (testing "the cited file changes, then another session corrects the fact, then removes it"
          (spit file "two")
          (is (str/includes? (:text (facts/recall! later "hello")) "check first: build.clj changed"))
          (save! first-session "Run the integration tests with ./gate --all." {"replaces" tests})
          (is (re-find #"(?s)changed.*--all\.$" (:text (facts/recall! later "hello"))))
          (facts/forget! first-session tests)
          (is (str/includes? (:text (facts/recall! later "hello")) (str "[" tests "] was removed")))
          (is (nil? (facts/recall! later "hello"))))
        (testing "another project gets only facts for every project"
          (is (= 1 (:count (facts/recall! (facts/open settings "/other") "integration tests with Argo")))))))))

(deftest a-session-in-a-directory-of-the-repository-judges-only-the-files-that-it-can-read
  (with-project
    (fn [_ {:keys [workspace] :as settings}]
      (is (zero? (:exit (sh "git" "init" "-q" "--template=" workspace))))
      (let [docs (doto (io/file workspace "docs") .mkdir)
            inside (facts/open (assoc settings :workspace (str docs)) "/p")]
        (spit (io/file workspace "build.clj") "one")
        (spit (io/file docs "guide.md") "one")
        (save! (facts/open settings "/p") "The build needs a gate." {"sources" ["build.clj" "docs/guide.md"]})
        (save! inside "The guide\u2028explains the gate." {"sources" ["guide.md"]})
        (is (not-any? :stale (concat (facts/all inside) (facts/all (facts/open settings "/p")))))
        (spit (io/file docs "guide.md") "two")
        (is (= [["docs/guide.md"] ["docs/guide.md"]] (map :stale (facts/all inside)) (map :stale (facts/all (facts/open settings "/p")))))
        (testing "a line separator in a fact does not make a resumed chat get it again"
          (let [{:keys [text]} (facts/recall! (facts/open settings "/p") "Which gate?")]
            (is (= 2 (count (re-seq #"\[m-" text))))
            (is (nil? (facts/recall! (facts/open settings "/p" [{:role "user" :content "x" :context text}]) "Which gate?")))))))))

(deftest rare-words-decide-which-facts-fit-in-the-limit
  (with-project
    (fn [_ settings]
      (let [store (facts/open settings "/p")]
        (dotimes [i 30] (save! store (str "The invoice service has a queue number " i " for its worker.")))
        (save! store "The invoice service rounds half up in RoundingPolicy.")
        (let [{:keys [text] n :count} (facts/recall! (facts/open settings "/p") "Which rounding does the invoice service use?")]
          (is (<= 1 n 6))
          (is (str/includes? (second (str/split-lines text)) "RoundingPolicy")))))))

(deftest a-damaged-line-loses-only-its-own-fact-and-nothing-is-saved-without-history
  (with-project
    (fn [root settings]
      (let [store (facts/open settings "/p")]
        (save! store "First kept fact.")
        (let [file (first (filter #(str/starts-with? (.getName %) "memory-") (.listFiles (io/file root "state"))))]
          (is (= "rw-------" (java.nio.file.attribute.PosixFilePermissions/toString
                              (Files/getPosixFilePermissions (.toPath file) (make-array java.nio.file.LinkOption 0)))))
          (spit file "{:id \"m-broken\" :text \"half" :append true)
          (save! store "Second kept fact.")
          (is (= ["Second kept fact." "First kept fact."] (map :text (facts/all (facts/open settings "/p")))))))
      (is (thrown-with-msg? Exception #"does not persist" (save! (facts/open (assoc settings :no-history true) "/p") "x")))
      (doseq [[options message] [[{"sources" ["missing.clj"]} #"No such file"] [{"replaces" "m-none"} #"No fact"]
                                 [{"scope" "world"} #"project"] [{"sources" "a.clj"} #"vector"]]]
        (is (thrown-with-msg? Exception message (save! (facts/open settings "/p") "A fact." options)))))))

(deftest worktrees-of-one-repository-share-a-project
  (with-project
    (fn [root {:keys [workspace]}]
      (let [git! (fn [& args] (let [{:keys [exit err]} (apply sh "git" "-C" workspace "-c" "core.hooksPath=/dev/null" args)] (is (zero? exit) err)))
            linked (io/file root "linked")
            before (git/project workspace)]
        (git! "init" "-q" "-b" "main")
        (is (= before (git/project workspace)) "Facts from before git init must stay visible.")
        (git! "-c" "user.name=T" "-c" "user.email=t@example.org" "commit-tree" "4b825dc642cb6eb9a060e54bf8d69288fbee4904" "-m" "x")
        (git! "worktree" "add" "-q" "--orphan" "-b" "topic" (str linked))
        (is (= (git/project workspace) (git/project (str linked))))
        (is (not= (git/project workspace) (git/project (str root))))))))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "c" :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text] (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- messages [requests n] (get-in @requests [n :body :messages]))

(deftest the-agent-saves-a-fact-and-a-new-session-receives-it-with-the-prompt
  (with-project
    (fn [_ settings]
      (http/with-provider :openai-chat [(cell "(memory/save \"Invoices round half up.\" {:sources [\"see the ledger team\"]})")
                                        (answer "Saved.") (answer "Half up.") (answer "Again.")]
        (fn [connection requests]
          (let [events (atom [])
                open #(session/open-session (assoc settings :connection connection :model "m" :save? true :interactive? true :memory true
                                                   :resume % :event! (fn [e] (swap! events conj e)) :approve (constantly false)))
                first-session (open nil)]
            ((:prompt! first-session) "Remember how we round.")
            ((:close! first-session))
            (let [s (open nil)]
              ((:prompt! s) "How do invoices round?")
              (let [prompt (:content (peek (messages requests 2)))]
                (is (str/starts-with? prompt "How do invoices round?\n\n<memory>"))
                (is (str/includes? prompt "Invoices round half up.")))
              (is (= "How do invoices round?" (:content (first (:messages @(:state s))))))
              (is (some #(= "Memory · 1 fact · (memory)" (:text %)) @events))
              ((:close! s))
              (testing "a resumed conversation sends the same bytes again"
                (let [s (open (:id s))]
                  ((:prompt! s) "ok")
                  (is (= (peek (messages requests 2)) (nth (messages requests 3) 1)))
                  ((:close! s)))))))))))

(deftest the-agent-gets-a-fact-again-after-a-failed-request-and-hears-when-the-person-removes-it
  (with-project
    (fn [_ settings]
      (let [id (save! (facts/open settings (:workspace settings)) "Invoices round half up." {"always" true})]
        (http/with-provider :openai-chat [(http/respond 400 {} "{\"error\":{\"message\":\"no\"}}") (answer "One.") (answer "Two.") (answer "Three.")]
          (fn [connection requests]
            (let [open #(session/open-session (assoc settings :connection connection :model "m" :save? true :interactive? true :memory true
                                                     :resume % :event! identity :approve (constantly false)))
                  prompt #(:content (peek (messages requests %)))
                  s (open nil)]
              (is (thrown? Exception ((:prompt! s) "hello")))
              ((:prompt! s) "hello again")
              (is (every? #(str/includes? (prompt %) "Invoices round half up.") [0 1]))
              ((:close! s))
              (testing "after a restart it is not repeated, and its removal is news"
                (let [s (open (:id s))]
                  ((:prompt! s) "and now?")
                  (is (= "and now?" (prompt 2)))
                  (facts/forget! (facts/open settings (:workspace settings)) id)
                  ((:prompt! s) "and then?")
                  (is (str/includes? (prompt 3) (str "[" id "] was removed")))
                  ((:close! s)))))))))))

(defn- outbox [settings]
  (filter #(.isFile %) (file-seq (io/file (:state-dir settings) "memory-outbox"))))

(defn- shared-session [settings connection url options]
  (session/open-session (merge settings {:connection connection :model "m" :save? true :interactive? true
                                         :mcp {:hindsight {:url url}} :memory {:shared {:type :hindsight :server :hindsight}}
                                         :event! identity :approve (constantly false)} options)))

(deftest a-server-gets-only-what-belongs-to-it
  (with-project
    (fn [_ settings]
      (let [calls (atom [])
            down? (atom true)
            long-answer (answer (apply str (repeat 40 "A long final answer. ")))
            retained #(keep (fn [[tool {:keys [content]}]] (when (= tool "retain") content)) @calls)
            chat! (fn [connection url options prompt]
                    (let [s (shared-session settings connection url options)]
                      ((:prompt! s) prompt)
                      ((:close! s))))]
        (with-redefs [mcp/call (fn [_ _ tool arguments]
                                 (when @down? (throw (ex-info "HTTP 503" {})))
                                 (swap! calls conj [tool arguments])
                                 {:content [{:type "text" :text "{}"}] :error? (str/includes? (str (:content arguments)) "refuse me")})]
          (http/with-provider :openai-chat (repeat 7 long-answer)
            (fn [connection _]
              (chat! connection "http://127.0.0.1:1/a" {} "This is for the first server.")
              (chat! connection "http://127.0.0.1:1/a" {} "Please refuse me, first server.")
              (is (= 2 (count (outbox settings))))
              (reset! down? false)
              (chat! connection "http://127.0.0.1:1/b" {} "This is for the second server.")
              (is (await! #(= 1 (count (retained)))))
              (is (str/includes? (first (retained)) "for the second server"))
              (testing "one refused item does not hold back the others"
                (chat! connection "http://127.0.0.1:1/a" {} "Another one for the first server.")
                (is (await! #(some (fn [text] (str/includes? text "Another one")) (retained))))
                (is (some #(str/includes? % "This is for the first server") (retained)))
                (is (= 1 (count (outbox settings)))))
              (testing "an item is given up only after refusals that are far apart"
                (let [[item] (outbox settings)
                      earlier (io/file (.getParentFile item) (str/replace (.getName item) #"^refused-\d+-" "refused-1000-"))]
                  (is (re-find #"^refused-\d+-" (.getName item)))
                  (.setLastModified item 1000)
                  (chat! connection "http://127.0.0.1:1/a" {} "hi")
                  (is (= [item] (outbox settings)))
                  (.renameTo item earlier)
                  (chat! connection "http://127.0.0.1:1/a" {} "hi")
                  (is (await! #(empty? (outbox settings))))))
              (testing "a chat that is not saved stays here"
                (reset! calls [])
                (chat! connection "http://127.0.0.1:1/b" {:save? false :no-history true} "A long private question about invoices.")
                (Thread/sleep 200)
                (is (empty? @calls))))))))))

(deftest files-from-an-editor-are-not-part-of-the-text-that-is-shared
  (let [embedded #(str "\n" attachment/embedded-label ":\n\n" %1 "\nURI: \"file:///a\"\n\n" %2 "\n" %1 "\n")]
    (is (= "Explain\n\n[Embedded file]\n\nand\n[Embedded file]\nplease"
           (attachment/without-embedded (str "Explain\n" (embedded "`````" "secret ```` \n```\nmore") "\nand" (embedded "```" "secret") "please"))))
    (is (= (count "[Embedded file]") (count (str/trim (attachment/without-embedded (embedded "```" (apply str (repeat 200000 "x\n"))))))))))

(deftest a-shared-server-answers-during-the-turn-and-receives-only-the-conversation
  (with-project
    (fn [_ settings]
      (let [calls (atom [])
            ready (promise)
            reply (fn [value] {:content [{:type "text" :text (json/write-str value)}] :error? false})]
        (with-redefs [mcp/call (fn [_ server tool arguments]
                                 (swap! calls conj [server tool arguments])
                                 (if (= tool "recall")
                                   (do (deref ready 5000 nil)
                                       (reply {:results [{:text "The ledger team\nowns rounding." :mentioned_at "2026-08-03T10:00:00Z"}]}))
                                   (reply {:status "accepted"})))]
          (http/with-provider :openai-chat [(fn [exchange] (deliver ready true) (Thread/sleep 300) ((cell "(+ 40 2)") exchange))
                                            (answer (apply str (repeat 40 "A long final answer. ")))
                                            (fn [exchange] (Thread/sleep 300) ((cell "(+ 40 3)") exchange))
                                            (answer "The same.")]
            (fn [connection requests]
              (let [s (session/open-session (assoc settings :connection connection :model "m" :save? true :interactive? true
                                                   :mcp {:hindsight {:url "http://127.0.0.1:1/mcp"}} :memory {:shared {:type :hindsight :server :hindsight}}
                                                   :event! identity :approve (constantly false)))]
                ((:prompt! s) "Who decides how invoices round?")
                (is (not (str/includes? (str (messages requests 0)) "ledger team")))
                (is (str/includes? (:content (peek (messages requests 1))) "- The ledger team owns rounding. (2026-08-03)"))
                ((:prompt! s) "And who decides how credit notes round?")
                (is (not (str/includes? (:content (peek (messages requests 3))) "ledger team")) "The same result is given once.")
                ((:close! s))
                (is (await! #(some (fn [[_ tool]] (= tool "retain")) @calls)))
                (let [[server _ {:keys [content tags]}] (peek @calls)]
                  (is (= [:hindsight ["project:work"]] [server tags]))
                  (is (str/includes? content "[role: user]\nWho decides"))
                  (is (not (re-find #"\b42\b|ledger team" content))))
                (is (await! #(empty? (outbox settings))))))))))))

(deftest a-server-that-fails-is-reported-once-and-does-not-lose-what-it-should-retain
  (with-project
    (fn [_ settings]
      (let [events (atom [])]
        (with-redefs [mcp/call (fn [& _] (throw (ex-info "MCP server hindsight: HTTP 401" {})))]
          (http/with-provider :openai-chat (repeatedly 2 #(answer (apply str (repeat 40 "A long final answer. "))))
            (fn [connection _]
              (let [s (session/open-session (assoc settings :connection connection :model "m" :save? true :interactive? true
                                                   :mcp {:hindsight {:url "http://127.0.0.1:1/mcp"}} :memory {:shared {:type :hindsight :server :hindsight}}
                                                   :event! #(swap! events conj %) :approve (constantly false)))]
                ((:prompt! s) "Who decides how invoices round?")
                ((:prompt! s) "And who decided that before them?")
                ((:close! s))))))
        (is (= 1 (count (filter #(str/starts-with? (str (:text %)) "Shared memory:") @events))))
        (is (= 1 (count (outbox settings))))))))
