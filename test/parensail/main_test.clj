(ns parensail.main-test
  "The exit code and the output that scripts get."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is use-fixtures]]
            [parensail.image :as image]
            [parensail.launch :as launch]
            [parensail.main :as main]
            [parensail.platform :as platform]
            [parensail.platform.program :as program]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.script :as script]
            [parensail.session.core :as session]
            [parensail.session.history :as history]
            [parensail.ui.glass :as glass]
            [parensail.ui.overview :as overview]
            [support.http :as http])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.io Closeable OutputStream PrintStream StringWriter]
           [java.net InetSocketAddress]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]))

(use-fixtures :each (fn [test!] (with-redefs [launch/terminal? (constantly false)] (test!))))

(def ^:private chat {:id "a" :state "idle" :title "Check the total" :workspace "/work"})

(defn- with-directory! [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "main" (make-array FileAttribute 0))))]
    (try (f root)
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- start
  "The exit code, the output and the errors of a command line."
  [& args]
  (binding [*out* (StringWriter.) *err* (StringWriter.)]
    (let [exit (apply main/start args)]
      [exit (str *out*) (str *err*)])))

(defn- run-with
  "The result of a command line while these chats are open."
  [chats & args]
  (with-redefs [peers/conditions (constantly chats)] (apply start args)))

(defn- run [& args] (apply run-with [chat] args))

(defn- lose-output!
  "Runs a command with stdout on a stream that refuses each write."
  [& args]
  (let [stdout System/out]
    (with-open [out (PrintStream. (doto (OutputStream/nullOutputStream) .close))
                writer (io/writer out)]
      (try
        (System/setOut out)
        (binding [*out* writer *err* (StringWriter.)]
          [(apply main/start args) (str *err*)])
        (finally (System/setOut stdout))))))

(defn- lost? [[exit errors]]
  (and (= 1 exit) (re-matches #"(?i).*output.*not.*writ.*\R" errors)))

(deftest an-open-chat-survives-an-update-that-drops-the-spelling-of-its-command-line
  (let [opened (atom nil)]
    (System/setProperty "parensail.resume" (pr-str {:resume "abc"}))
    (try
      (with-redefs [launch/run! (fn [opts] (reset! opened opts) nil)]
        (doseq [args [["--resume" "abc" "--full"] ["--full" "--sessions"] ["resume" "abc" "--full"]]]
          (reset! opened nil)
          (is (= 0 (first (apply run args))))
          (is (= {:command "resume" :resume "abc" :full true} @opened))))
      (finally (System/clearProperty "parensail.resume")))))

(deftest scripts-can-list-open-chats
  (let [[exit out err] (run "status")]
    (is (= [0 ""] [exit err]))
    (is (= [chat] (map #(json/read-str % :key-fn keyword) (str/split-lines out)))))
  (let [[exit out err] (run "chats")]
    (is (= [0 ""] [exit err]))
    (is (str/includes? out (:title chat)))))

(deftest a-brief-status-has-no-text-of-a-chat
  (let [text {:title "PRIVATE title" :workspace "/PRIVATE/work" :question "PRIVATE question" :said "PRIVATE answer" :step "cell"
              :error "PRIVATE error" :arguments {:key "PRIVATE"}}
        chats [(merge text {:id "b65b47e2-b5d5-448a-99b7-6d42731721d1" :state "idle" :quietSeconds 90 :jobs 2})
               (merge text {:id "b65b47e2-b5d5-448a-99b7-6d42731721d2" :state "works" :quietSeconds 0 :jobs 0})
               (merge text {:id "b65b47e2-b5d5-448a-99b7-6d42731721d3" :state "asks" :quietSeconds 5 :jobs 1})
               {:id "b65b47e2-b5d5-448a-99b7-6d42731721d4" :state "silent" :workspace "/PRIVATE/work"}
               {:id "b65b47e2-b5d5-448a-99b7-6d42731721d5" :state "unknown" :workspace "/PRIVATE/work"}
               ;; Another process gives the values, so each can be text.
               {:id "PRIVATE" :state "PRIVATE state" :quietSeconds "PRIVATE" :jobs ["PRIVATE"]}]
        lines (fn [out] (map #(json/read-str % :key-fn keyword) (str/split-lines out)))
        [exit out err] (run-with chats "status" "--brief")]
    (is (= [0 ""] [exit err]))
    (is (not (str/includes? out "PRIVATE")))
    (is (= [{:id "b65b47e2-b5d5-448a-99b7-6d42731721d1" :state "idle" :quietSeconds 90 :jobs 2 :waiting false}
            {:id "b65b47e2-b5d5-448a-99b7-6d42731721d2" :state "works" :quietSeconds 0 :jobs 0 :waiting false}
            {:id "b65b47e2-b5d5-448a-99b7-6d42731721d3" :state "asks" :quietSeconds 5 :jobs 1 :waiting true}
            {:id "b65b47e2-b5d5-448a-99b7-6d42731721d4" :state "silent" :quietSeconds nil :jobs nil :waiting false}
            {:id "b65b47e2-b5d5-448a-99b7-6d42731721d5" :state "unknown" :quietSeconds nil :jobs nil :waiting false}
            {:id nil :state "unknown" :quietSeconds nil :jobs nil :waiting false}]
           (lines out)))
    (is (= chats (lines (second (run-with chats "status")))))
    (is (= [0 "" ""] (run-with [] "status" "--brief")))))

(defn- with-peers!
  "Calls f with an atom of the IDs that were asked, while a chat is open for each
  [id workspace answer]. One without an answer has ended its server, but not its process."
  [settings chats f]
  (let [asked (atom [])
        open-chats peers/open-chats
        servers (vec (for [[id workspace answer] chats]
                       (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
                         (.createContext server "/" (reify HttpHandler
                                                      (handle [_ exchange]
                                                        (swap! asked conj id)
                                                        ((http/respond 200 {} answer) exchange)
                                                        (.close exchange))))
                         (.start server)
                         (peers/publish! settings {:id id :url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/")
                                                   :secret "s" :workspace workspace})
                         (when-not answer (.stop server 0))
                         server)))]
    (try
      ;; The command line reads the open chats of the person, which a test must not ask.
      (with-redefs [peers/open-chats (fn [_ id] (open-chats settings id))] (f asked))
      (finally (run! #(HttpServer/.stop % 0) servers)))))

(deftest a-status-of-one-workspace-asks-no-chat-of-another
  (with-directory!
    (fn [root]
      (let [folder (fn [& names] (str (doto ^java.io.File (apply io/file root names) .mkdir)))
            work (folder "work")
            link (io/file root "link")
            [here silent below beside :as ids] (map #(str "b65b47e2-b5d5-448a-99b7-6d42731721d" %) (range 1 5))
            answer (json/write-str {:state "idle" :title "PRIVATE" :quietSeconds 9 :jobs 0})
            lines (fn [out] (into #{} (map #(json/read-str % :key-fn keyword)) (str/split-lines out)))
            launched-in (System/getProperty "parensail.workspace")]
        (with-peers! {:state-dir (str (io/file root "state"))}
          [[here work answer] [silent work nil] [below (folder "work" "inner") answer] [beside (folder "work-2") answer]]
          (fn [asked]
            (try
              (Files/createSymbolicLink (.toPath link) (.toPath (io/file work)) (make-array FileAttribute 0))
              (System/setProperty "parensail.workspace" (str root))
              (doseq [args [["status" "-C" work] ["-C" (str link) "status"] ["status" "--workspace" "link"]]
                      :let [[exit out err] (apply start args)]]
                (is (= [0 ""] [exit err]))
                (is (= #{{:id here :workspace work :state "idle" :title "PRIVATE" :quietSeconds 9 :jobs 0}
                         {:id silent :workspace work :state "silent"}}
                       (lines out))))
              (let [[exit out err] (start "status" "-C" (str link) "--brief")]
                (is (= [0 ""] [exit err]))
                (is (= #{{:id here :state "idle" :quietSeconds 9 :jobs 0 :waiting false}
                         {:id silent :state "silent" :quietSeconds nil :jobs nil :waiting false}}
                       (lines out))))
              (is (= [0 "" ""] (start "status" "-C" (folder "empty"))))
              (let [[exit out err] (start "status" "-C" "missing" "--brief")]
                (is (= [1 ""] [exit out]))
                (is (str/includes? err "must be a directory")))
              (is (= #{here} (set @asked)))
              (is (= (set ids) (into #{} (map :id) (lines (second (start "status"))))))
              (is (= #{here below beside} (set @asked)))
              (finally
                (io/delete-file link true)
                (if launched-in (System/setProperty "parensail.workspace" launched-in) (System/clearProperty "parensail.workspace"))))))))))

(deftest the-chats-of-one-workspace-leave-every-other-chat-alone
  (with-directory!
    (fn [root]
      (let [folder (fn [& names] (str (doto ^java.io.File (apply io/file root names) .mkdir)))
            work (folder "work")
            beside (folder "work-2")
            link (io/file root "link")
            settings {:state-dir (str (io/file root "state"))}
            ;; One answer for each path that the screen reads.
            answer (json/write-str {:state "asks" :title "Deploy" :id "q" :text "Run it?" :folder work :done true})
            screen (atom nil)
            launched-in (System/getProperty "parensail.workspace")]
        (with-peers! settings [["here" work answer] ["below" (folder "work" "inner") answer] ["beside" beside answer]
                               ;; Its file still names the directory that it has left.
                               ["leaving" work (json/write-str {:state "asks" :id "q" :text "Run it?" :folder beside :done true})]]
          (fn [asked]
            (try
              (Files/createSymbolicLink (.toPath link) (.toPath (io/file work)) (make-array FileAttribute 0))
              (System/setProperty "parensail.workspace" (str root))
              (doseq [args [["chats" "-C" work] ["-C" (str link) "chats"] ["chats" "--workspace" "link"]]
                      :let [[exit out err] (apply start args)]]
                (is (= [0 ""] [exit err]))
                (is (str/includes? out "2 open chats"))
                (is (not (str/includes? out "work-2"))))
              (let [[exit out err] (start "chats" "-C" (folder "empty"))]
                (is (= [0 ""] [exit err]))
                (is (str/includes? out "0 open chats")))
              (let [[exit out err] (start "chats" "-C" "missing")]
                (is (= [1 ""] [exit out]))
                (is (str/includes? err "must be a directory")))
              (with-redefs [launch/terminal? (constantly true)
                            glass/able? (constantly true)
                            overview/show! (fn [given] (reset! screen given))]
                (start "chats" "-C" "link"))
              (let [{:keys [question answer!]} @screen]
                (is (= "Run it?" (:text (question "here"))))
                (is (true? (answer! "here" "q" true)))
                (is (nil? (question "leaving")))
                (doseq [id ["below" "beside"]]
                  (is (nil? (question id)))
                  (is (false? (answer! id "q" true))))
                (is (= #{"here" "leaving"} (set @asked)))
                (let [[{:keys [url secret]}] (filter #(= "here" (:id %)) (peers/open-chats {} nil))]
                  (peers/publish! settings {:id "here" :url url :secret secret :workspace beside}))
                (reset! asked [])
                (is (nil? (question "here")))
                (is (false? (answer! "here" "q" true)))
                (is (= [] @asked)))
              (finally
                (io/delete-file link true)
                (if launched-in (System/setProperty "parensail.workspace" launched-in) (System/clearProperty "parensail.workspace"))))))))))

(deftest scripts-can-list-saved-chats
  (with-directory!
    (fn [root]
      (let [settings {:state-dir (str (io/file root "state"))}
            config (doto (io/file root "config.edn") (spit (pr-str settings)))
            [work beside empty] (map #(doto (io/file root %) .mkdir) ["work" "work-2" "empty"])]
        (doseq [[folder prompt] [[work "Check the total"] [beside "Fix the date"]]]
          (with-open [^Closeable session (history/open-session (assoc settings :workspace (str folder)) nil)]
            (history/save! session {:model "model-a" :interrupted? false :messages [{:role "user" :content prompt}]})))
        (let [[exit out err] (run "-C" (str work) "chats" "--saved" "--config" (str config))]
          (is (= [0 ""] [exit err]))
          (is (str/includes? out "Check the total"))
          (is (not (str/includes? out "Fix the date"))))
        (is (= [0 "No saved sessions.\n" ""] (run "chats" "--saved" "-C" (str empty) "--config" (str config))))
        (is (= [1 ""] (take 2 (run "chats" "--saved" "-C" (str (io/file root "missing")) "--config" (str config)))))
        (doseq [command [["chats" "--saved"]]
                :let [args (conj command "--config" (str config))
                      [exit out err] (apply run args)]]
          (is (= [0 ""] [exit err]))
          (is (str/includes? out "Check the total"))
          (is (lost? (apply lose-output! args))))))))

(deftest a-list-of-chats-refuses-what-it-would-ignore
  (are [args] (let [[exit out err] (apply run args)]
                (and (= [1 ""] [exit out]) (str/starts-with? err "parensail: ")))
    ["status" "42"]
    ["chats" "42"]
    ["status" "--auto"]
    ["chats" "--brief"]
    ["--brief"]
    ["--auto" "status"]
    ["chats" "--saved" "42"]
    ["status" "--eval" "42"]))

(deftest a-full-disk-fails-the-process
  (let [full (io/file "/dev/full")]
    (when (.exists full)
      (let [command [(str (System/getProperty "java.home") "/bin/java") "--enable-native-access=ALL-UNNAMED"
                     "-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "parensail.main" "--version"]
            builder (doto (ProcessBuilder. ^java.util.List command) (.redirectOutput full))
            ;; Java can print its options from the environment on stderr. It needs the locale for the class path.
            _ (doto (.environment builder) .clear (.put "LANG" (platform/locale)))
            process (program/start! builder)]
        (try
          (when (is (.waitFor process 60 TimeUnit/SECONDS) "The command did not end.")
            (is (lost? [(.exitValue process) (slurp (.getErrorStream process))])))
          (finally (.destroyForcibly process)))))))

(deftest a-pipe-preserves-definitions-and-only-exits-between-cells
  (with-directory!
    (fn [root]
      (let [forms (str "(defn add-one [n]\n  (inc n))\n"
                       "(add-one 41)\n"
                       "(count \"a\n\n(exit)\nb\")\n"
                       "(exit)\n(spit \"after\" \"unexpected\")\n")
            out (with-in-str forms
                  (with-out-str (script/run! {:workspace (str root) :direct? true} nil)))]
        (is (= ["42" "11"] (rest (str/split-lines out))))
        (is (not (.exists (io/file root "after"))))))))

(deftest a-command-fails-when-its-output-cannot-be-written
  (doseq [args [["--version"] ["acp" "--help"]]]
    (let [[exit out err] (apply run args)]
      (is (= [0 ""] [exit err]))
      (is (not (str/blank? out)))
      (binding [*flush-on-newline* false]
        (is (lost? (apply lose-output! args)))))))

(deftest an-error-after-a-lost-output-keeps-its-code-and-message
  (doseq [[code error] [[1 (ex-info "The REPL ended." {})] [130 (InterruptedException.)]]]
    (with-redefs [launch/run! (fn [_] (println 3) (throw error))]
      (let [[exit out err] (run "repl")]
        (is (= [code "3\n"] [exit out]))
        (is (= [exit err] (lose-output! "repl")))))))

(deftest a-lost-write-does-not-change-how-acp-or-a-chat-ends
  (with-redefs [launch/run! (fn [_] (println "Reply."))]
    (is (= [0 ""] (lose-output! "acp"))))
  (with-redefs [launch/terminal? (constantly true)
                launch/run! (fn [_] (println "Restart.") :reload)]
    (is (= [75 ""] (lose-output!)))))

(deftest an-answer-that-cannot-be-written-fails-without-another-request
  (with-directory!
    (fn [root]
      (let [answer (http/sse {:choices [{:delta {:content "The report."} :finish_reason "stop"}]} "[DONE]")]
        (http/with-provider :openai-chat [answer answer]
          (fn [connection requests]
            ;; The model needs neither a live image nor a REPL to answer in this process.
            (with-redefs [launch/run! #(script/run! (assoc % :workspace (str root) :connection connection :model "model-a") nil)
                          image/open (constantly nil)
                          session/warm! (constantly nil)]
              (is (= [0 "The report.\n" ""] (run "Write the report")))
              (is (lost? (lose-output! "Write the report")))
              (is (= 2 (count @requests))))))))))
