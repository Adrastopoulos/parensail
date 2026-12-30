(ns parensail.workspace.host-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.approval :as approval]
            [parensail.workspace.host :as host])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(deftest commands-use-the-selected-directory-and-cannot-run-on-refusal
  (let [dir (.toFile (Files/createTempDirectory "project" (make-array FileAttribute 0)))
        target (io/file dir "out")
        run #(host/run {:workspace (.getCanonicalPath dir) :approve %}
                       "/bin/sh" "-c" "printf '%s' \"${PARENSAIL_API_KEY-unset}\" > out; exit 7")]
    (try
      (is (thrown-with-msg? Exception #"declined" (run (constantly false))))
      (is (not (.exists target)))
      (is (= 7 (:exit (run (constantly true)))))
      (is (= "unset" (slurp target)))
      (finally (io/delete-file target true) (io/delete-file dir)))))

(deftest one-string-is-a-shell-line-that-the-person-reads-as-written
  (let [seen (atom [])
        events (atom [])
        run (partial host/run {:workspace "/" :approve #(swap! seen conj %) :event! #(swap! events conj %)})
        line "printf 'a b' | tr a c && echo \"$HOME\" | wc -l"]
    (is (str/starts-with? (:out (run line)) "c b"))
    (is (str/includes? (:text (approval/panel (peek @seen))) (str "Run on host: " line "\n")))
    (is (= [:command :output :exit] (dedupe (map :type @events))))
    (is (= [line] (:args (first @events))))
    ;; The shell runs some commands itself, and no program has their name.
    (is (str/ends-with? (:out (run "command -v sh")) "/sh\n"))
    (is (not (zero? (:exit (run "command -v no-such-program")))))
    (doseq [line ["git push" "make && git commit -m x"]]
      (is (str/includes? (:text (approval/panel {:outside-sandbox (host/argv [line])})) "hooks can run")))
    (is (= "set\n" (:out (run "X=set printenv X"))))
    (is (= "a  b\n" (:out (run "/bin/echo" "a  b"))))))

(deftest project-commands-can-edit-the-workspace-but-cannot-access-host-files-or-git
  (let [root (.toFile (Files/createTempDirectory "project" (make-array FileAttribute 0)))
        project (io/file root "work")
        outside (io/file root "private")
        git (io/file project ".git")
        run (partial host/project {:workspace project})]
    (try
      (.mkdirs git)
      (spit outside "outside")
      (is (zero? (:exit (run "sh" "-c" "printf changed > file"))))
      (is (= "changed" (:out (run "cat" "file"))))
      (is (not (zero? (:exit (run "cat" "../private")))))
      (is (not (zero? (:exit (run "sh" "-c" "printf changed > ../private")))))
      (is (not (zero? (:exit (run "touch" ".git/config")))))
      (is (= "outside" (slurp outside)))
      (is (not (.exists (io/file git "config"))))
      (is (= "unset" (:out (run "sh" "-c" "printf '%s' \"${PARENSAIL_API_KEY-unset}\""))))
      (is (not (zero? (:exit (run "-p" "(version 1)(allow default)" "cat" "../private")))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-project [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "project" (make-array FileAttribute 0))))
        project (io/file root "my project")]
    (.mkdirs project)
    (try (f root project)
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-build-can-report-progress-before-completion-and-limits-are-enforced
  (with-project
    (fn [_ project]
      (let [started (promise)
            running (future (host/project {:workspace project :progress! #(deliver started %)
                                           :command-timeout-seconds 10}
                                          "sh" "-c" "printf progress; exec sleep 30"))]
        (try
          (is (= "progress" (deref started 5000 :no-output)))
          (is (not (realized? running)))
          (finally (future-cancel running)))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exceeded"
                              (host/project {:workspace project :command-timeout-seconds 1}
                                            "sleep" "30")))))))

(deftest platform-python-imports-a-module-from-the-workspace
  (with-project
    (fn [_ project]
      (spit (io/file project "price.py") "def total(items):\n    return sum(items)\n")
      (spit (io/file project "check.py") "import json\nfrom price import total\nprint(json.dumps(total([1, 2])))\n")
      (is (= {:exit 0 :out "3\n"} (host/project {:workspace project} "python3" "check.py"))))))

(deftest a-command-cannot-lose-its-result-or-reach-other-files-through-its-temporary-home
  (with-project
    (fn [root project]
      (let [outside (io/file root "outside")
            _ (spit outside "outside")
            {:keys [exit out]}
            (host/project {:workspace project} "sh" "-c"
                          "cd; mkdir locked; ln -s \"$1\" locked/link; chmod 500 locked; pwd" "sh" (str root))]
        (is (zero? exit))
        (is (not (.exists (io/file (str/trim out)))))
        (is (= "outside" (slurp outside)))))))

(deftest a-command-cannot-redirect-the-removal-of-its-temporary-home
  (with-project
    (fn [root project]
      ;; An empty directory is the only one that a redirected removal could delete.
      (let [outside (doto (io/file root "outside") .mkdir)
            {:keys [out]}
            (host/project {:workspace project} "sh" "-c"
                          "echo \"$HOME\"; rmdir \"$HOME\" && ln -s \"$1\" \"$HOME\"" "sh" (str outside))]
        ;; A system can also refuse to replace the home.
        (is (.isDirectory outside))
        (is (Files/notExists (.toPath (io/file (first (str/split-lines out)))) (into-array [LinkOption/NOFOLLOW_LINKS])))))))

(deftest an-inspection-reads-the-workspace-but-not-libraries-and-cannot-write-anywhere
  (with-project
    (fn [root project]
      (let [inspect (partial host/inspect {:workspace project})
            library (first (filter #(str/ends-with? % ".jar")
                                   (str/split (System/getProperty "java.class.path") #":")))]
        (spit (io/file project "file") "kept")
        (spit (io/file root "private") "private")
        (is (= {:exit 0 :out "kept"} (inspect "cat" "file")))
        (doseq [path ["../private" library]]
          (is (not (zero? (:exit (inspect "cat" path)))) path))
        (doseq [script ["printf changed > file" "touch new" "touch ../new" "cd; touch new" "mktemp"]]
          (is (not (zero? (:exit (inspect "sh" "-c" script)))) script))
        (is (= "kept" (slurp (io/file project "file"))))))))

(defn- prepare-library! [store group artifact]
  (let [base (str/join "/" [store ".m2/repository" (str/replace group "." "/") artifact "1.0" (str artifact "-1.0")])]
    (io/make-parents base)
    (spit (str base ".jar") "")
    (spit (str base ".pom")
          (format (str "<project><modelVersion>4.0.0</modelVersion><groupId>%s</groupId>"
                       "<artifactId>%s</artifactId><version>1.0</version></project>") group artifact))
    (str base ".jar")))

(defn- check-prepared-libraries [folder]
  (with-project
    (fn [root project]
      (let [store (io/file root folder)
            jars [(prepare-library! store "org.clojure" "clojure") (prepare-library! store "example" "library")]
            private (io/file root "private.jar")
            cli (-> (:out (sh "which" "clojure")) str/trim io/file .getCanonicalFile .getParentFile .getParent)
            configure! #(spit (io/file project "deps.edn")
                              {:deps (zipmap (conj % 'org.clojure/clojure) (repeat {:mvn/version "1.0"}))})
            classpath #(host/project {:workspace project} "clojure" "-Srepro" "-Spath")
            resolved? (fn [{:keys [exit out]}] (and (zero? exit) (every? #(str/includes? out %) jars)))
            properties {"parensail.clojure" cli "parensail.deps" (str store)}
            previous (into {} (map (fn [k] [k (System/getProperty k)])) (keys properties))]
        (try
          (run! (fn [[k v]] (System/setProperty k v)) properties)
          (configure! ['example/library 'example/missing])
          (let [{:keys [exit err]} (classpath)]
            (is (not (zero? exit)))
            (is (str/includes? err "example:missing")))
          (configure! ['example/library])
          (is (resolved? (classpath)))
          ;; The host can cache a classpath that the sandbox cannot read.
          (spit private "private")
          (let [cache (first (filter #(str/ends-with? % ".cp") (file-seq (io/file project ".cpcache"))))]
            (spit cache (str private)))
          (is (resolved? (classpath)))
          (is (not (zero? (:exit (host/project {:workspace project} "touch" (first jars))))))
          (finally
            (run! (fn [[k v]] (if v (System/setProperty k v) (System/clearProperty k))) previous)))))))

(deftest clojure-resolves-only-prepared-libraries-and-cannot-change-them
  ;; The CLI splits its options at spaces.
  (run! check-prepared-libraries ["libraries" "prepared libraries"]))

(deftest error-headers-never-put-credentials-in-the-chat
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/")]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (with-open [x exchange]
                          (doseq [header ["Set-Cookie" "Set-Cookie2" "WWW-Authenticate" "X-Access-Token" "Location"]]
                            (.set (.getResponseHeaders x) header "private"))
                          (.set (.getResponseHeaders x) "Retry-After" "35")
                          (.sendResponseHeaders x 429 -1)))))
    (.start server)
    (try (is (= {:status 429 :body "" :headers {"retry-after" "35"}} (host/fetch (constantly true) url)))
         (finally (.stop server 0)))))

(deftest authorizing-one-get-does-not-authorize-a-redirect
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        paths (atom [])
        url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/start")]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (with-open [x exchange]
                          (swap! paths conj (str (.getRequestURI x)))
                          (.set (.getResponseHeaders x) "Location" "/other")
                          (.sendResponseHeaders x 302 -1)))))
    (.start server)
    (try
      (is (thrown-with-msg? Exception #"declined" (host/fetch (constantly false) url)))
      (is (empty? @paths))
      (is (= {:status 302 :headers {"location" "/other"} :location "/other" :body ""} (host/fetch #(= url (:GET %)) url)))
      (is (= ["/start"] @paths))
      (finally (.stop server 0)))))
