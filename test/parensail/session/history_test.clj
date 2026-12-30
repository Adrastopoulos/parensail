(ns parensail.session.history-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.history :as history])
  (:import [java.io Closeable File IOException RandomAccessFile]
           [java.nio.file Files FileVisitOption LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private first-turn
  {:model "model-a" :effort "high" :interrupted? false
   :messages [{:role "user" :content "  Fix\n\u001b[31m the 🐛\u202e bug "}
              {:role "assistant" :content ""
               :tool_calls [{:id "call_1" :type "function"
                             :function {:name "repl" :arguments "{\"code\":\"(+ 1 2)\"}"}}]}
              {:role "tool" :tool_call_id "call_1" :content "3\né\u2028\ud83d"}]})

(def ^:private stopped-turn
  (-> first-turn
      (update :messages conj {:role "assistant" :content "Fixed."})
      (assoc :pending "Now\ntest it" :interrupted? true)))

(defn- with-dirs [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "history" (make-array FileAttribute 0))))
        [workspace other] (map #(doto (io/file root %) .mkdir) ["project" "other"])
        settings {:workspace (str workspace) :state-dir (io/file root "state" "sessions")}]
    (try (f settings (assoc settings :workspace (str other)))
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- saved-files [settings]
  (filter #(str/ends-with? (.getName ^File %) ".jsonl") (file-seq (:state-dir settings))))

(defn- create [settings & snapshots]
  (with-open [^Closeable session (history/open-session settings nil)]
    (run! #(history/save! session %) snapshots)
    (:id session)))

(defn- resume [settings selector]
  (with-open [^Closeable session (history/open-session settings selector)]
    (:snapshot session)))

(deftest a-resumed-session-has-its-last-save-and-nothing-private
  (with-dirs
    (fn [settings _]
      (let [private (-> (update stopped-turn :messages
                                (partial mapv #(with-meta (assoc % :reasoning_content "sealed") {:wire "sealed"})))
                        (assoc-in [:messages 1 :tool_calls 0 :extra_content] "sealed")
                        (assoc :api-key "sealed" :connection {:api-key (constantly "sealed")}))
            id (create settings first-turn private)]
        (is (not (str/includes? (slurp (first (saved-files settings))) "sealed")))
        (is (= stopped-turn (resume settings :latest) (resume settings (subs id 0 8))))
        (is (= [{:id id :model "model-a" :title "Fix [31m the 🐛 bug" :interrupted? true}]
               (map #(dissoc % :updated-at) (history/recent settings))))
        (testing "a changed history replaces the messages that differ"
          (let [shorter (update first-turn :messages #(conj (subvec % 0 1) {:role "assistant" :content "No."}))]
            (with-open [^Closeable session (history/open-session settings id)]
              (history/save! session shorter))
            (is (= shorter (resume settings id)))))))))

(deftest a-name-replaces-the-first-prompt-in-the-list-and-survives-a-resume
  (with-dirs
    (fn [settings _]
      (let [id (create settings first-turn (assoc stopped-turn :name "Fix the bug"))]
        (is (= ["Fix the bug"] (map :title (history/recent settings))))
        (is (= "Fix the bug" (:name (resume settings id))))))))

(deftest a-save-cut-at-any-byte-leaves-the-previous-save-and-a-usable-session
  (with-dirs
    (fn [settings _]
      (let [id (create settings first-turn)
            file (first (saved-files settings))
            before (.length ^File file)
            recovered? (fn [cut]
                         (with-open [out (RandomAccessFile. ^File file "rw")] (.setLength out cut))
                         (and (= first-turn (resume settings id))
                              (= [["model-a" false]]
                                 (map (juxt :model :interrupted?) (history/recent settings)))))]
        (with-open [^Closeable session (history/open-session settings id)]
          (history/save! session stopped-turn))
        (is (empty? (remove recovered? (range (dec (.length ^File file)) (dec before) -1))))
        (spit file "[{\"role\":\"user\"" :append true)
        (with-open [^Closeable session (history/open-session settings id)]
          (.interrupt (Thread/currentThread))
          (history/save! session stopped-turn)
          (is (Thread/interrupted))
          (history/save! session (assoc stopped-turn :model "model-b")))
        (is (= (assoc stopped-turn :model "model-b") (resume settings id)))))))

(deftest only-one-process-can-write-a-session
  (with-dirs
    (fn [settings _]
      (let [id (create settings first-turn)
            attempt (pr-str `(do (require 'parensail.session.history)
                                 (try (.close (history/open-session ~(update settings :state-dir str) ~id))
                                      (print "opened")
                                      (catch Exception e# (print (ex-message e#))))))
            other-process #(:out (sh (str (System/getProperty "java.home") "/bin/java")
                                     "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" attempt))
            in-use (str "Session " id " is in use.")
            session (history/open-session settings id)]
        (with-open [^Closeable _ session]
          ;; Neither a refused open nor a list can release the lock.
          (is (thrown-with-msg? Exception #"in use" (resume settings id)))
          (is (= [id] (map :id (history/recent settings))))
          (is (= in-use (other-process))))
        (is (= "opened" (other-process)))
        (with-open [^Closeable _ (history/open-session settings id)]
          (.close ^Closeable session)
          (is (thrown-with-msg? Exception #"in use" (resume settings id)))
          (is (thrown-with-msg? Exception #"Unable to save" (history/save! session stopped-turn))))
        (is (= first-turn (resume settings id)))))))

(deftest sessions-stay-in-private-storage-for-one-workspace
  (with-dirs
    (fn [{:keys [workspace ^File state-dir] :as settings} other]
      (.mkdirs state-dir)
      (.setReadable state-dir true false)
      (let [id (create settings first-turn)
            [^File file] (saved-files settings)]
        (doseq [^File file (file-seq state-dir)]
          (is (= (if (.isDirectory file) "rwx------" "rw-------")
                 (PosixFilePermissions/toString
                  (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0))))))
        (is (empty? (history/recent other)))
        (doseq [selector [:latest id (str "../" (.getName (.getParentFile file)) "/" id) ""]]
          (is (= {:not-found true} (try (resume other selector) (catch Exception e (ex-data e))))))
        (testing "a link to another session is not a session"
          (create other first-turn)
          (let [dir (.getParentFile ^File (first (remove #{file} (saved-files settings))))]
            (Files/createSymbolicLink (.toPath (io/file dir (.getName file))) (.toPath file)
                                      (make-array FileAttribute 0))
            (is (thrown-with-msg? Exception #"No session" (resume other id))))))
      (testing "the workspace cannot hold the store, directly or through a link"
        (let [link (io/file (.getParentFile state-dir) "link")]
          (Files/createSymbolicLink (.toPath link) (.toPath (io/file workspace)) (make-array FileAttribute 0))
          (doseq [dir [(io/file workspace "state") (io/file link "state")]]
            (is (thrown-with-msg? Exception #"outside the workspace"
                                  (history/open-session (assoc settings :state-dir dir) nil))))
          (is (empty? (.list (io/file workspace))))
          (io/delete-file link))))))

(deftest lists-are-newest-first-without-empty-sessions-and-survive-damage
  (with-dirs
    (fn [settings _]
      (let [[old damaged] (repeatedly 2 #(create settings first-turn))
            new (create settings (assoc first-turn :pending (str/join (repeat 10000 "x"))))
            file (fn [id] (first (filter #(str/includes? (str %) id) (saved-files settings))))]
        (create settings)
        (create settings {:model "model-a" :messages []})
        (is (= 3 (count (saved-files settings))))
        (spit (file damaged) "damage\n" :append true)
        (doseq [[id time] {old 1000 damaged 2000 new 3000}] (.setLastModified ^File (file id) time))
        (is (= [[new 3000 "Fix [31m the 🐛 bug"] [damaged 2000 "[unreadable session]"] [old 1000 "Fix [31m the 🐛 bug"]]
               (map (juxt :id :updated-at :title) (history/recent settings))))
        (is (thrown-with-msg? Exception (re-pattern (str damaged " is malformed")) (resume settings damaged)))
        (is (= first-turn (dissoc (resume settings :latest) :pending)))))))

(def ^:private legacy-id "cbf5fff2-1111-4222-8333-444455556666")
(def ^:private legacy-turn
  {:model "model-a" :effort "high" :interrupted? true
   :messages [{:role "user" :content "Fix the é bug"} {:role "assistant" :content "Which one?"}]})
(def ^:private legacy-text
  ;; Exact bytes from before saves had a directory.
  (str "[{\"role\":\"user\",\"content\":\"Fix the \\u00e9 bug\"},{\"role\":\"assistant\",\"content\":\"Which one?\"}]\n"
       "{\"model\":\"model-a\",\"effort\":\"high\",\"interrupted?\":true,\"keep\":0,\"title\":\"Fix the \\u00e9 bug\"}\n"))
(def ^:private next-turn (update legacy-turn :messages conj {:role "user" :content "The second one"}))

(defn- with-three-dirs
  "Calls f with the settings of three directories that share one storage directory."
  [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "global" (make-array FileAttribute 0))))
        settings (fn [name] {:workspace (str (doto (io/file root name) .mkdir)) :state-dir (io/file root "state")})]
    (try (apply f (map settings ["old" "new" "third"]))
         (finally (with-open [paths (Files/walk (.toPath root) (make-array FileVisitOption 0))]
                    (run! #(Files/delete %) (reverse (iterator-seq (.iterator paths)))))))))

(defn- store ^File [{:keys [state-dir ^String workspace]}]
  (io/file state-dir (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256")
                                                         (.getBytes workspace "UTF-8")))))

(defn- journal! ^File [settings id text]
  (doto (io/file (store settings) (str id ".jsonl")) io/make-parents (spit text)))

(defn- link! [link target]
  (Files/createSymbolicLink (.toPath (io/file link)) (.toPath (io/file target)) (make-array FileAttribute 0)))

(defn- contents
  "Everything in the storage directory that a lookup could change."
  [{:keys [state-dir]}]
  (let [no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]
    (into {} (for [^File file (file-seq state-dir)
                   :let [^Path path (.toPath file)]]
               [(str file) [(str (Files/getLastModifiedTime path no-follow))
                            (PosixFilePermissions/toString (Files/getPosixFilePermissions path no-follow))
                            ;; Closing a lock file here would drop the lock of this process.
                            (when (str/ends-with? (str file) ".jsonl") (slurp file))]]))))

(defn- anywhere [settings] (assoc settings :global-resume? true))

(defn- not-found? [f & args]
  (= {:not-found true} (try (apply f args) (catch clojure.lang.ExceptionInfo e (ex-data e)))))

(deftest a-session-from-another-directory-continues-in-its-own-store
  (with-three-dirs
    (fn [old new third]
      (let [file (journal! old legacy-id legacy-text)
            place #(select-keys (history/locate % "cbf5") [:id :workspace :local?])]
        (testing "a save without a directory has one only where its store proves it"
          (is (= {:id legacy-id :workspace (:workspace old) :local? true} (place old)))
          (is (= {:id legacy-id :workspace nil :local? false} (place new)))
          (is (= [(history/locate new legacy-id)] (history/all-recent new)))
          (is (= "Fix the é bug" (:title (history/locate new legacy-id)))))
        (testing "other directories find it only by an ID and on request"
          (is (empty? (history/recent new)))
          (is (not-found? resume new legacy-id))
          (is (not-found? resume (anywhere new) :latest))
          (is (not-found? history/fork-state (anywhere new) legacy-id nil)))
        (with-open [^Closeable session (history/open-session (anywhere new) "CBF5FFF2")]
          (is (= legacy-turn (:snapshot session)))
          (history/save! session next-turn))
        (is (str/starts-with? (slurp file) legacy-text))
        (is (= [file] (filter #(str/ends-with? (str %) ".jsonl") (file-seq (:state-dir old)))))
        (is (= [true true false] (map (comp :local? place) [old new third])))
        (is (= #{(:workspace new)} (set (map (comp :workspace place) [old new third]))))
        (is (= next-turn (resume old :latest) (resume old legacy-id) (resume (anywhere third) legacy-id)))
        (is (empty? (history/recent new)))))))

(deftest a-list-of-all-directories-needs-no-workspace
  (with-three-dirs
    (fn [old new third]
      (let [everywhere (dissoc old :workspace)
            listed #(map (juxt :id :workspace :title :local?) (history/all-recent everywhere))]
        (is (empty? (listed)))
        (is (not (.exists ^File (:state-dir old))))
        (let [[a b] (map #(create % next-turn) [old new])]
          (.setLastModified (journal! third legacy-id legacy-text) 1000)
          (doseq [[settings id time] [[old a 2000] [new b 3000]]]
            (.setLastModified (io/file (store settings) (str id ".jsonl")) time))
          (is (= [[b (:workspace new) "Fix the é bug" false]
                  [a (:workspace old) "Fix the é bug" false]
                  [legacy-id nil "Fix the é bug" false]]
                 (listed))))))))

(deftest storage-that-cannot-be-read-is-an-error-and-not-an-empty-list
  (with-three-dirs
    (fn [{:keys [^File state-dir] :as old} new _]
      (let [everywhere (dissoc old :workspace)
            mode! #(Files/setPosixFilePermissions (.toPath ^File %1) (PosixFilePermissions/fromString %2))
            fails? (fn [use] (is (instance? IOException (try (use) nil (catch Exception e (ex-cause e))))))]
        (testing "a file in the place of the directory"
          (spit state-dir "")
          (fails? #(history/all-recent everywhere))
          (io/delete-file state-dir))
        (journal! old legacy-id legacy-text)
        (create new next-turn)
        ;; Without the right to list it, or without the right to enter it.
        (doseq [dir [state-dir (store old)], mode ["---------" "-wx------" "r--------"]]
          (testing (str dir " " mode)
            (mode! dir mode)
            ;; An administrator can read everything.
            (when-not (= "root" (System/getProperty "user.name"))
              (run! fails? [#(history/all-recent everywhere) #(history/all-recent old) #(history/locate new legacy-id)])
              (when (= dir (store old)) (fails? #(history/recent old))))
            (mode! dir "rwx------")))
        (is (= 2 (count (history/all-recent everywhere))))))))

(deftest a-chat-can-be-resumed-when-another-store-cannot-be-read
  (with-three-dirs
    (fn [old new third]
      (let [id (create new next-turn)
            mode! #(Files/setPosixFilePermissions (.toPath ^File (store old)) (PosixFilePermissions/fromString %))]
        (run! #(journal! % legacy-id legacy-text) [old third])
        (try
          (doseq [mode ["---------" "rw-------"]]
            (mode! mode)
            (doseq [selector [id (subs id 0 8)]]
              (is (= id (:id (history/locate third selector))))
              (is (= next-turn (resume (anywhere third) selector))))
            (when (and (= mode "rw-------") (not= "root" (System/getProperty "user.name")))
              (testing "a visible copy still counts even when its attributes cannot be read"
                (is (instance? IOException (try (resume (anywhere new) legacy-id) nil (catch Exception e (ex-cause e))))))))
          (finally (mode! "rwx------")))))))

(deftest a-moved-session-keeps-its-id-lock-and-store
  (with-three-dirs
    (fn [old new _]
      (with-open [^Closeable session (history/open-session old nil)]
        (history/save! session legacy-turn)
        (is (= (:workspace old) (:workspace (history/locate new (:id session)))))
        (history/save! session (assoc next-turn :workspace (:workspace new)))
        (is (= {:id (:id session) :workspace (:workspace new)}
               (select-keys (history/locate old (:id session)) [:id :workspace])))
        (is (thrown-with-msg? Exception #"in use" (resume (anywhere new) (:id session)))))
      (is (= next-turn (resume old :latest))))))

(deftest a-selector-that-does-not-name-one-usable-session-changes-nothing
  (with-three-dirs
    (fn [old new third]
      (let [[a b damaged copied] ["abcdef01-1111-4222-8333-444455556666" "abcdef01-2222-4222-8333-444455556666"
                                  "dddddddd-1111-4222-8333-444455556666" "eeeeeeee-1111-4222-8333-444455556666"]]
        (doseq [[settings id text] [[old a legacy-text] [new b legacy-text] [old damaged (str legacy-text "damage\n")]
                                    [old copied legacy-text] [third copied legacy-text]]]
          (journal! settings id text))
        (io/make-parents (io/file (:state-dir old) "backup" "x"))
        (spit (io/file (:state-dir old) "backup" (str legacy-id ".jsonl")) legacy-text)
        (let [before (contents old)
              lookups [history/locate history/read-snapshot #(resume (anywhere %1) %2)]]
          (doseq [lookup lookups]
            (doseq [selector ["" "-" "Fix the é bug" legacy-id "abcdef011" "abcdef01_1111" (str a "0")
                              (str "../" (.getName (store old)) "/" a) "abcdef0?" "abcdef01-1111-4222-8333-444455556666.jsonl"]]
              (is (not-found? lookup third selector) (pr-str selector)))
            (doseq [selector ["a" "ABCDEF01" "abcdef01-"]]
              (is (thrown-with-msg? Exception (re-pattern (str "More than one session.* (" a ", " b "|" b ", " a ")"))
                                    (lookup third selector))))
            ;; The copies can differ, also when one is from this directory.
            (is (thrown-with-msg? Exception #"More than one session" (lookup third copied))))
          (is (thrown-with-msg? Exception #"malformed" (resume (anywhere new) damaged)))
          (is (thrown-with-msg? Exception #"malformed" (history/read-snapshot new damaged)))
          (is (= "[unreadable session]" (:title (history/locate new damaged))))
          (is (= [a b] (map #(:id (history/locate third %)) ["ABCDEF01-1" "abcdef01-2"])))
          (is (= before (contents old))))))))

(deftest a-search-never-follows-a-link
  (with-three-dirs
    (fn [old new third]
      (let [outside (doto (io/file (:workspace third) "outside") .mkdir)
            planted (io/file outside (str legacy-id ".jsonl"))
            locked "abcdef01-1111-4222-8333-444455556666"
            lock-target (io/file outside "lock-target")
            listed #(map :id (history/all-recent new))]
        (spit planted legacy-text)
        (journal! old locked legacy-text)
        (link! (io/file (store old) (str legacy-id ".jsonl")) planted)
        (link! (store new) outside)
        (link! (io/file (store old) (str locked ".lock")) lock-target)
        (is (= [locked] (listed)))
        (doseq [lookup [history/locate history/read-snapshot #(resume (anywhere %1) %2)]]
          (is (not-found? lookup old legacy-id)))
        (testing "the store of this directory"
          (doseq [use [history/storage-directory history/storage-directory! history/recent #(history/open-session % nil) #(resume % legacy-id)]]
            (is (thrown-with-msg? Exception #"not a link" (use new)))))
        (testing "a lock file, whether its target exists or not"
          (is (thrown-with-msg? Exception #"Unable to open" (resume old locked)))
          (is (not (.exists lock-target)))
          (spit lock-target "keep")
          (is (thrown-with-msg? Exception #"Unable to open" (resume (anywhere third) locked)))
          (is (= "keep" (slurp lock-target)))
          (is (= legacy-turn (select-keys (history/read-snapshot third locked) (keys legacy-turn)))))))))

(deftest a-workspace-and-the-storage-cannot-contain-each-other
  (with-three-dirs
    (fn [old _ _]
      (journal! old legacy-id legacy-text)
      (let [{:keys [^File state-dir]} old
            before (contents old)]
        (doseq [workspace [(.getParentFile state-dir) state-dir (store old)]
                use [history/check-storage! history/storage-directory history/storage-directory! history/recent history/all-recent #(history/locate % legacy-id)
                     #(history/read-snapshot % legacy-id) #(history/open-session (anywhere %) legacy-id)
                     #(history/open-session % nil)]]
          (is (thrown-with-msg? Exception #"outside the workspace" (use (assoc old :workspace (str workspace))))))
        (is (nil? (history/check-storage! old)))
        (is (= before (contents old)))))))

(deftest only-a-write-creates-the-private-directory-of-a-workspace
  (with-three-dirs
    (fn [{:keys [^File state-dir] :as old} _ _]
      (is (= (store old) (history/storage-directory old)))
      (is (empty? (history/all-recent old)))
      (is (not (.exists state-dir)))
      (is (= (store old) (history/storage-directory! old) (history/storage-directory! old)))
      (is (= #{"rwx------"} (set (map second (vals (contents old)))))))))

(deftest a-session-in-use-can-be-read-but-not-opened
  (with-three-dirs
    (fn [old new _]
      (with-open [^Closeable session (history/open-session old nil)]
        (let [{:keys [id path]} session
              read-it #(history/read-snapshot new (subs id 0 8))
              attempt (pr-str `(do (require 'parensail.session.history)
                                   (try (.close (history/open-session ~(update (anywhere new) :state-dir str) ~id))
                                        (catch Exception e# (print (ex-message e#))))))]
          (is (not-found? read-it))
          (history/save! session legacy-turn)
          (history/save! session next-turn)
          (is (= (assoc next-turn :id id :workspace (:workspace old) :local? false :title "Fix the é bug")
                 (dissoc (read-it) :updated-at)))
          (testing "part of a save is not a save, and stays for the owner to replace"
            (doseq [part ["[{\"role\":\"user\"" ",\"content\":\"x\"}]\n" "{\"model\":\"model-b\",\"keep\":0"]]
              (spit path part :append true)
              (let [before (contents old)]
                (is (= next-turn (select-keys (read-it) (keys next-turn))))
                (is (= before (contents old))))))
          (is (thrown-with-msg? Exception #"in use" (resume (anywhere new) id)))
          (is (= (str "Session " id " is in use.")
                 (:out (sh (str (System/getProperty "java.home") "/bin/java")
                           "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" attempt))))
          (history/save! session legacy-turn)
          (is (= legacy-turn (select-keys (read-it) (keys legacy-turn)))))))))

(defn- with-store [f]
  (let [root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "journal-" (make-array FileAttribute 0)))]
    (try
      (f {:workspace (doto (io/file root "project") .mkdir) :state-dir (io/file root "state")})
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest growing-checkpoints-and-earlier-edits
  (with-store
    (fn [settings]
      (let [initial {:model "offline" :messages [] :pending "Queued" :interrupted? true}
            transcript (into [{} {:role "user" :content "Initial"}]
                             (map #(hash-map :role "assistant" :content (str %))) (range 160))
            edited (assoc-in transcript [64 :content] "revision")
            revised {:model "offline" :interrupted? false :messages (subvec edited 1)}
            final (assoc revised :messages (subvec (assoc-in edited [1 :content] "New goal") 1 90))
            id (with-open [store (history/open-session settings nil)]
                 (history/save! store initial)
                 (is (= "Queued" (:title (first (history/recent settings)))))
                 (doseq [end (range 2 (inc (count transcript)))]
                   (history/save! store (assoc final :messages (subvec transcript 1 end))))
                 (is (= "Initial" (:title (first (history/recent settings)))))
                 (let [invalid (assoc-in transcript [96 :role] "system")]
                   (is (thrown-with-msg? Exception #"only user"
                                         (history/save! store (assoc revised :messages (subvec invalid 1))))))
                 (history/save! store revised)
                 (:id store))]
        (is (= revised (resume settings id)))
        (with-open [store (history/open-session settings id)] (history/save! store final))
        (is (= final (resume settings id)))
        (is (= "New goal" (:title (first (history/recent settings)))))
        (with-open [store (history/open-session settings id)] (history/save! store initial))
        (is (= initial (resume settings id)))
        (is (= "Queued" (:title (first (history/recent settings)))))))))

(deftest a-torn-result-keeps-the-last-complete-provisional-batch
  (with-store
    (fn [settings]
      (let [call (fn [id] {:id id :type "function" :function {:name "repl" :arguments "{}"}})
            skipped (fn [id] {:role "tool" :tool_call_id id :skipped? true :content "Interrupted."})
            batch {:model "offline" :interrupted? true
                   :messages [{:role "user" :content "Check both shards."}
                              {:role "assistant" :content "" :tool_calls [(call "a") (call "b")]}
                              (skipped "a") (skipped "b")]}
            partial (assoc-in batch [:messages 2] {:role "tool" :tool_call_id "a" :content "Done"})
            done (assoc-in partial [:messages 3] {:role "tool" :tool_call_id "b" :content "Done"})
            corrected (update partial :messages conj {:role "user" :content "Do not retry shard B."})
            [id path] (with-open [store (history/open-session settings nil)]
                        (doseq [snapshot [batch partial done]] (history/save! store snapshot))
                        [(:id store) (:path store)])]
        (is (= done (resume settings id)))
        (with-open [file (RandomAccessFile. ^File path "rw")]
          (.setLength file (dec (.length file))))
        (is (= partial (resume settings id)))
        (with-open [store (history/open-session settings id)] (history/save! store corrected))
        (is (= corrected (resume settings id)))))))

(deftest torn-large-round-never-reappears-after-another-save
  (with-store
    (fn [settings]
      (let [pending {:model "offline" :pending "Review" :interrupted? true :messages []}
            round {:model "offline" :interrupted? true
                   :messages [{:role "user" :content "Review again"}
                              {:role "assistant" :content "" :tool_calls
                               [{:id "t" :type "function" :function {:name "repl" :arguments "{}"}}]}
                              {:role "tool" :tool_call_id "t" :content (.repeat "é\n" 1500)}]}
            replacement (assoc pending :pending "New request")]
        (doseq [boundary [:inside-array :after-array :inside-state :before-lf]]
          (let [[id ^File path] (with-open [store (history/open-session settings nil)]
                                  (history/save! store pending)
                                  (history/save! store round)
                                  [(:id store) (:path store)])]
            (with-open [file (RandomAccessFile. path "rw")]
              (.readLine file)
              (.readLine file)
              (let [end (.getFilePointer file)]
                (.setLength file (case boundary
                                   :inside-array 8192 :after-array end
                                   :inside-state (inc end) :before-lf (dec (.length file))))))
            (is (= pending (resume settings id)))
            (is (= "Review" (some #(when (= id (:id %)) (:title %)) (history/recent settings))))
            (with-open [store (history/open-session settings id)] (history/save! store replacement))
            (is (= replacement (resume settings id)))))))))
