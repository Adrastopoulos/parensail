(ns parensail.history-global-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.history :as history])
  (:import [java.io Closeable File]
           [java.nio.file Files FileVisitOption LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private legacy-id "cbf5fff2-1111-4222-8333-444455556666")
(def ^:private legacy-turn
  {:model "model-a" :effort "high" :interrupted? true
   :messages [{:role "user" :content "Fix the é bug"} {:role "assistant" :content "Which one?"}]})
(def ^:private legacy-text
  ;; Exact bytes from before saves had a directory.
  (str "[{\"role\":\"user\",\"content\":\"Fix the \\u00e9 bug\"},{\"role\":\"assistant\",\"content\":\"Which one?\"}]\n"
       "{\"model\":\"model-a\",\"effort\":\"high\",\"interrupted?\":true,\"keep\":0,\"title\":\"Fix the \\u00e9 bug\"}\n"))
(def ^:private next-turn (update legacy-turn :messages conj {:role "user" :content "The second one"}))

(defn- with-dirs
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

(defn- resume [settings selector]
  (with-open [^Closeable session (history/open-session settings selector)] (:snapshot session)))

(defn- not-found? [f & args]
  (= {:not-found true} (try (apply f args) (catch clojure.lang.ExceptionInfo e (ex-data e)))))

(deftest a-session-from-another-directory-continues-in-its-own-store
  (with-dirs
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

(deftest a-moved-session-keeps-its-id-lock-and-store
  (with-dirs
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
  (with-dirs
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
  (with-dirs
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
  (with-dirs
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
  (with-dirs
    (fn [{:keys [^File state-dir] :as old} _ _]
      (is (= (store old) (history/storage-directory old)))
      (is (empty? (history/all-recent old)))
      (is (not (.exists state-dir)))
      (is (= (store old) (history/storage-directory! old) (history/storage-directory! old)))
      (is (= #{"rwx------"} (set (map second (vals (contents old)))))))))

(deftest a-session-in-use-can-be-read-but-not-opened
  (with-dirs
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
