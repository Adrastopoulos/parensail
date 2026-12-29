(ns parensail.session.history-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.history :as history])
  (:import [java.io Closeable File RandomAccessFile]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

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
