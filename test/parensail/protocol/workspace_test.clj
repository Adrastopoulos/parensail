(ns parensail.protocol.workspace-test
  "Opens chats in real processes of their own, and looks at what is left of them."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is testing]]
            [parensail.platform.program :as program]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.protocol.desktop :as desktop]
            [parensail.protocol.workspace :as workspace]
            [parensail.session.history :as history]
            [support.http :as http])
  (:import [java.io BufferedReader Closeable Writer]
           [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]))

(defn- eventually [f]
  (let [end (+ (System/nanoTime) 30000000000)]
    (loop [] (or (f) (when (< (System/nanoTime) end) (Thread/sleep 20) (recur))))))

(defn- bridge-owner
  "The child JVM of a separate bridge uses the same Java executable as the bridge."
  [^Process bridge]
  (let [java (.orElseThrow (.command (.info bridge)))]
    (with-open [children (.children bridge)]
      (some #(when (= java (.orElse (.command (.info ^ProcessHandle %)) nil)) %)
            (iterator-seq (.iterator children))))))

(defn- with-settings
  "Calls f with the :file of the settings, the :settings, a :work folder, its :root, the
  :requests to the model, and the :calls that the bridge gives to its client."
  [responders f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "workspace" (make-array FileAttribute 0))))
        work (doto (io/file root "work") .mkdir)
        file (io/file root "config.edn")
        start! program/converse!
        owners (atom [])
        ;; Keep each real handle at launch. A short-lived child can be gone before a
        ;; process listing, and the test runner can use a different Java launcher.
        observe! (fn [^ProcessBuilder builder]
                   (let [process (start! builder)]
                     (when (= "parensail.session.owner" (last (.command builder)))
                       (swap! owners conj process))
                     process))]
    (try
      (http/with-provider :openai-chat responders
        (fn [{:keys [base-url]} requests]
          (spit (io/file root "key") http/api-key)
          (spit file (pr-str {:provider "local" :model "m" :state-dir (str (io/file root "state"))
                              :memory false :agents false :commands false
                              :providers {:local {:protocol :openai-chat :base-url base-url :api-key-file "key"}}}))
          (with-redefs [program/converse! observe!]
            (f {:root root :work (str work) :file (str file) :settings {:state-dir (io/file root "state") :workspace (str work)}
                :requests requests :owners owners
                :calls (with-redefs [desktop/serve! identity] (workspace/serve! {:config (str file)}))}))))
      (finally
        (doseq [^Process owner @owners :when (.isAlive owner)] (.destroy owner) (.get (.onExit owner) 20 TimeUnit/SECONDS))
        (run! #(io/delete-file % true) (reverse (file-seq root)))))))

(defn- bridge! ^Process [file]
  (.start (doto (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java") "--enable-native-access=ALL-UNNAMED"
                                                  "-cp" (System/getProperty "java.class.path")
                                                  "clojure.main" "-m" "parensail.main" "bridge" "--config" file])
            (.redirectError ProcessBuilder$Redirect/DISCARD))))

(defn- request! [^Process bridge request]
  (doto ^Writer (io/writer (.getOutputStream bridge)) (.write (str (json/write-str request) "\n")) .flush))

(defn- block-start!
  "Makes a start wait without an end, for a key that nobody writes."
  [{:keys [root]}]
  (io/delete-file (io/file root "key"))
  (is (zero? (:exit (shell/sh "mkfifo" (str (io/file root "key")))))))

(deftest a-chat-outlives-its-bridge-and-ends-only-by-an-idle-close
  (let [gate (promise)]
    (with-settings [(fn [exchange] @gate ((http/sse {:choices [{:delta {:content "One."} :finish_reason "stop"}]} "[DONE]") exchange))]
      (fn [{:keys [file work settings calls requests root owners]}]
        (let [{:keys [open! view! act!]} calls
              bridge (bridge! file)
              _ (request! bridge {:id "1" :op "open" :workspace work})
              id (get-in (json/read-str (.readLine ^BufferedReader (io/reader (.getInputStream bridge))) :key-fn keyword) [:result :id])
              act (fn [op fields] (act! id op (merge {:id (str (random-uuid)) :generation (:generation (view! id nil nil))} fields)))]
          (is (some? id))
          (.close (.getOutputStream bridge))
          (is (.waitFor bridge 40 TimeUnit/SECONDS))
          (is (= [id] (map :id (peers/open-chats settings nil))))
          (let [owner (.get (ProcessHandle/of (:pid (first (peers/open-chats settings nil)))))]
            (is (true? (act "send" {:text "one"})))
            (is (eventually #(= 1 (count @requests))))
            (testing "a close is refused and ends nothing while the chat works"
              (is (false? (act "close" {})))
              (is (= "works" (:state (view! id nil nil)))))
            (deliver gate true)
            (is (eventually #(= "One." (:text (peek (:messages (view! id nil nil)))))))
            (is (eventually #(= "idle" (:state (view! id nil nil)))))
            (testing "the client gets the answer to its close before the chat is gone"
              (is (true? (eventually #(act "close" {})))))
            (.get (.onExit owner) 30 TimeUnit/SECONDS))
          (is (empty? (peers/open-chats settings nil)))
          (testing "a saved chat opens only in its own workspace, and only without another owner"
            (is (thrown-with-msg? Exception #"different workspace" (open! (str (doto (io/file root "other") .mkdir)) id)))
            (with-open [_ ^Closeable (history/open-session settings id)]
              (is (thrown-with-msg? Exception #"did not open" (open! work id)))
              (is (= [false] (map #(.isAlive ^Process %) @owners))))
            (is (= id (:id (open! work id))))
            (is (= ["one" "One."] (map :text (:messages (view! id nil nil)))))
            (let [owner (.get (ProcessHandle/of (:pid (first (peers/open-chats settings nil)))))]
              (is (true? (eventually #(act "close" {}))))
              (.get (.onExit owner) 30 TimeUnit/SECONDS))
            (is (= [false false] (map #(.isAlive ^Process %) @owners)))
            (.close ^Closeable (history/open-session settings id))))))))

(deftest a-start-that-takes-too-long-leaves-no-process
  (with-settings []
    (fn [{:keys [work calls settings owners] :as given}]
      (block-start! given)
      (with-redefs [workspace/start-limit-ms 3000]
        (let [opened (future (try ((:open! calls) work nil) (catch Exception e (ex-message e))))]
          (is (re-find #"in time" (str (deref opened 30000 :hangs))))
          (is (= [false] (map #(.isAlive ^Process %) @owners)))
          (is (empty? (peers/open-chats settings nil))))))))

(deftest a-bridge-that-ends-during-a-start-leaves-no-process
  (with-settings []
    (fn [{:keys [file work settings] :as given}]
      (block-start! given)
      (let [bridge (bridge! file)]
        (request! bridge {:id "1" :op "open" :workspace work})
        (let [^ProcessHandle owner (eventually #(bridge-owner bridge))]
          (is (some? owner))
          (.destroyForcibly bridge)
          (when owner (is (some? (.get (.onExit owner) 30 TimeUnit/SECONDS))))
          (is (empty? (peers/open-chats settings nil))))))))
