(ns parensail.workspace.code-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.workspace.code :as code]
            [parensail.session.core :as session])
  (:import [java.lang ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- fake [& modes]
  {:fake {:command (into [(.getCanonicalPath (io/file "test/support/language_server.py"))] modes) :extensions ["fake"]}})

(defn- with-project
  "Calls f with the project directory and a function that opens a service on it.
  That one takes settings, and returns a function to call an operation."
  [files f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "code" (make-array FileAttribute 0))))
        project (doto (io/file root "my project") .mkdir)
        services (atom [])
        open (fn [settings]
               (let [service (merge (code/open (merge {:workspace (str project) :dirs (atom []) :paths (atom []) :event! identity
                                                       :language-servers (fake)} settings))
                                    (select-keys settings [:idle-ms :patience-ms]))
                     operations (code/operations service {:approve (:approve settings (constantly true))})]
                 (swap! services conj service)
                 (fn [operation & args] (apply (get-in operations [(str "code/" operation) :invoke]) args))))]
    (doseq [[path text] files] (spit (io/file project path) text))
    (try (f project open)
         (finally
           (run! code/close! @services)
           (run! io/delete-file (reverse (file-seq root)))))))

(defn- places [result] (mapv (juxt :path :line) (:items result)))

(defn- run-id
  "Names one start of the server. In a sandbox, two servers can have the same process number."
  [call]
  (some #(second (re-matches #"run-(.+)" (:name %))) (:items (call "symbols" "run"))))

(defn- running? []
  (with-open [processes (.descendants (ProcessHandle/current))]
    (.anyMatch processes #(str/includes? (.orElse (.commandLine (.info ^ProcessHandle %)) "") "support/language_server.py"))))

(defn- eventually [f]
  (loop [n 100] (or (f) (when (pos? n) (Thread/sleep 50) (recur (dec n))))))

(deftest a-name-is-found-by-its-text-in-the-units-of-the-server
  (doseq [modes [[] ["utf-8"]]]
    (with-project {"a.fake" "x\n  🛒é🛒 save(saver, save)  \n" "b.fake" "save\n"}
      (fn [_ open]
        (let [call (open {:language-servers (apply fake modes)})]
          (is (= {:total 2 :items [{:path "a.fake" :line 2 :text "🛒é🛒 save(saver, save)"} {:path "b.fake" :line 1 :text "save"}]}
                 (call "references" "a.fake" 2 "save")
                 (call "references" "a.fake" 2 "save" 2)))
          (is (= [["a.fake" 2]] (places (call "references" "a.fake" 2 "saver"))))
          (is (thrown-with-msg? Exception #"\"save\" number 3 is not on line 2" (call "references" "a.fake" 2 "save" 3)))
          (is (thrown-with-msg? Exception #"It is on 2\." (call "references" "a.fake" 1 "save"))))))))

(deftest a-part-of-a-longer-name-is-another-name
  (with-project {"a.fake" "unsave\nsave\n"}
    (fn [_ open]
      (let [call (open {})]
        (is (thrown-with-msg? Exception #"only inside a longer name. It is on 2\." (call "references" "a.fake" 1 "save")))
        (is (= {:path "a.fake" :total 0 :items []} (call "outline" "a.fake")) "A file without declarations is no error.")))))

(deftest a-server-that-writes-into-the-project-gets-a-copy-of-that-directory
  (with-project {"a.fake" "save\n"}
    (fn [project open]
      (let [settings {:language-servers (assoc-in (fake "cache") [:fake :own-copy] {:folder ".tool" :except ".cache" :option :cache-in})}
            private (io/file (.getParentFile project) "private")]
        (doseq [file [".tool/config" ".tool/.cache/old"]] (io/make-parents (io/file project file)) (spit (io/file project file) "x"))
        (spit private "secret")
        (Files/createSymbolicLink (.toPath (io/file project ".tool/link")) (.toPath private) (make-array FileAttribute 0))
        (let [call (open settings)]
          (is (= 1 (:total (call "references" "a.fake" 1 "save"))))
          (is (= "run-config" (:name (first (:items (call "symbols" "run" "a.fake"))))) "without the old cache, and without what a link leads to"))
        (is (= [".cache" "config" "link"] (sort (.list (io/file project ".tool")))) "The project stays as it is.")))))

(deftest an-edit-is-visible-in-the-next-answer
  (with-project {"a.fake" "save\n" "b.fake" "save\n"}
    (fn [project open]
      (let [call (open {})]
        (is (= [["a.fake" 1] ["b.fake" 1]] (places (call "references" "a.fake" 1 "save"))))
        (spit (io/file project "a.fake") "x\nsave\n")
        (spit (io/file project "b.fake") "x\nx\nsave\n")
        (spit (io/file project "c.fake") "save\n")
        (is (= [["a.fake" 2] ["b.fake" 3] ["c.fake" 1]] (places (call "references" "a.fake" 2 "save"))))
        (io/delete-file (io/file project "b.fake"))
        (is (= [["a.fake" 2] ["c.fake" 1]] (places (call "references" "a.fake" 2 "save"))))))))

(deftest indexing-is-waited-for-and-an-unfinished-one-is-said
  (with-project {"a.fake" "save\n"}
    (fn [_ open]
      (let [events (atom [])
            answer ((open {:language-servers (fake "slow") :event! #(swap! events conj %)}) "references" "a.fake" 1 "save")]
        (is (= [["a.fake" 1]] (places answer)))
        (is (not (contains? answer :note)))
        (is (some #{{:type :status :text "Indexing Fake"}} @events)))
      (let [answer ((open {:language-servers (fake "endless") :patience-ms 1500}) "references" "a.fake" 1 "save")]
        (is (= 0 (:total answer)))
        (is (str/includes? (:note answer) "Fake is still indexing (Reading files)"))))))

(deftest a-server-that-stops-says-why-and-the-next-request-starts-another
  (with-project {"a.fake" "crash save\n"}
    (fn [_ open]
      (let [call (open {})
            first-run (run-id call)
            started (System/nanoTime)]
        (is (thrown-with-msg? Exception #"(?s)Fake server stopped with exit status 3\..*crashed on purpose"
                              (call "references" "a.fake" 1 "crash")))
        (is (< (- (System/nanoTime) started) 10000000000))
        (is (= [["a.fake" 1]] (places (call "references" "a.fake" 1 "save"))))
        (is (not= first-run (run-id call)))))))

(deftest an-idle-server-is-stopped-and-one-in-use-stays
  (with-project {"a.fake" "save\n"}
    (fn [_ open]
      ;; The time without use must be longer than the pause and the call below.
      (let [call (open {:idle-ms 2500})
            first-run (run-id call)]
        (Thread/sleep 400)
        (is (= first-run (run-id call)))
        (is (running?))
        (is (eventually #(not (running?))))
        (is (not= first-run (run-id call)))))))

(deftest a-link-that-leaves-the-workspace-gives-nothing-of-its-target
  (with-project {"a.fake" "save\n"}
    (fn [project open]
      (let [outside (io/file (.getParentFile project) "private.fake")]
        (spit outside "secret save\n")
        (Files/createSymbolicLink (.toPath (io/file project "link.fake")) (.toPath outside) (make-array FileAttribute 0))
        ;; A server on the host can read the target, which the workspace must not show.
        (let [call (open {:language-servers (assoc-in (fake) [:fake :host] true)})
              answer (call "references" "a.fake" 1 "save")]
          (is (= [{:path "a.fake" :line 1 :text "save"} {:path "link.fake" :line 1}] (:items answer)))
          (doseq [operation ["outline" "problems"]]
            (is (thrown-with-msg? Exception #"Cannot read link.fake" (call operation "link.fake"))))
          (doseq [path ["../private.fake" (str outside)]]
            (is (thrown-with-msg? Exception #"in the workspace" (call "outline" path)))))))))

(deftest a-server-on-the-host-asks-once-and-does-not-start-after-a-refusal
  (with-project {"a.fake" "save\n"}
    (fn [project open]
      (let [asked (atom [])
            servers (assoc-in (fake) [:fake :host] true)
            refused (open {:language-servers servers :approve (constantly false)})
            call (open {:language-servers servers :idle-ms 300 :approve #(do (swap! asked conj %) true)})]
        (is (thrown-with-msg? Exception #"declined" (refused "outline" "a.fake")))
        (is (run-id call))
        (is (eventually #(not (running?))))
        (is (run-id call))
        (is (= [{:outside-sandbox (get-in servers [:fake :command]) :cwd (str project) :language-server "Fake"}] @asked))))))

(deftest revoking-host-access-requires-fresh-consent-for-the-next-search
  (with-project {"a.fake" "save\n"}
    (fn [project _]
      (let [allowed? (atom true)
            opts {:workspace (str project) :interactive? true :event! identity :approve (fn [_] @allowed?)
                  :language-servers (assoc-in (fake) [:fake :host] true)}
            s (session/open-session opts)
            search #(session/evaluate! s "(code/references \"a.fake\" 1 \"save\")")]
        (try
          (is (= 1 (:total (edn/read-string (search)))))
          (reset! allowed? false)
          (code/revoke! (:navigation s))
          (is (thrown-with-msg? Exception #"declined" (search)))
          (finally ((:close! s))))))))

(deftest a-stopped-turn-cancels-its-request-and-keeps-the-server
  (with-project {"a.fake" "hang save\n"}
    (fn [_ open]
      (let [call (open {})
            first-run (run-id call)
            interrupted (promise)
            turn (Thread. #(try (call "references" "a.fake" 1 "hang")
                                (catch InterruptedException _ (deliver interrupted true))))]
        (.start turn)
        (Thread/sleep 500)
        (.interrupt turn)
        (is (true? (deref interrupted 5000 false)))
        (is (= [["a.fake" 1]] (places (call "references" "a.fake" 1 "save"))))
        (is (= #{(str "run-" first-run) "cancelled-1"} (set (map :name (:items (call "symbols" "run"))))))))))

(deftest a-long-answer-comes-in-parts-that-fit-in-one-result
  (with-project {"a.fake" (str/join "\n" (repeat 450 (str "save" (apply str (repeat 150 " x")))))}
    (fn [_ open]
      (let [call (open {})
            parts (loop [parts [], from 1]
                    (let [{:keys [items next] :as part} (call "references" "a.fake" 1 "save" {"from" from})]
                      (is (< (count (pr-str part)) 16384))
                      (if next (recur (conj parts items) (parse-long (re-find #"\d+" next))) (conj parts items))))]
        (is (= (range 1 451) (map :line (apply concat parts))))))))

(deftest cells-that-ask-at-the-same-time-share-one-server-and-all-get-its-answer
  (with-project {"a.fake" "save\n"}
    (fn [_ open]
      (let [runs (doall (pmap run-id (repeat 6 (open {}))))]
        (is (some? (first runs)))
        (is (= 1 (count (distinct runs))))))))

(deftest a-missing-server-or-setting-names-what-to-do
  (with-project {"a.fake" "save\n" "b.other" "save\n"}
    (fn [_ open]
      (is (thrown-with-msg? Exception #"install fake-lsp"
                            ((open {:language-servers {:fake {:command ["fake-lsp"] :extensions ["fake"]}}}) "outline" "a.fake")))
      (is (thrown-with-msg? Exception #"\.other files" ((open {}) "outline" "b.other")))
      (is (thrown-with-msg? Exception #":command and :extensions" (open {:language-servers {:fake {:command "fake"}}}))))))

(deftest the-server-outlives-the-repl-but-not-the-session-and-needs-a-writable-one
  (with-project {"a.fake" "save\n"}
    (fn [project _]
      (let [settings {:workspace (str project) :interactive? true :event! identity :approve (constantly true) :language-servers (fake)}
            s (session/open-session settings)
            run-id #(session/evaluate! s "(some #(when (str/starts-with? (:name %) \"run\") (:name %)) (:items (code/symbols \"run\")))")]
        (try
          (let [first-run (run-id)]
            (session/add-read! s (str (io/file (System/getProperty "java.home") "release")))
            (testing "a new read path restarts both"
              (is (not= first-run (run-id))))
            (let [second-run (run-id)]
              (.close ^java.io.Closeable (first (reset-vals! (:worker s) nil)))
              (is (= second-run (run-id)))))
          (finally ((:close! s))))
        (is (eventually #(not (running?))))
        (let [reader (session/open-session (assoc settings :read-only? true))]
          (try (is (not-any? #(str/starts-with? % "code/") (keys (:operations reader))))
               (finally ((:close! reader)))))))))
