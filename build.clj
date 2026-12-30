(ns build
  "Makes an installation of the sources in the current directory. bin/build starts
  this. Arguments: the checkout, and \"here\" if the installation can use the JDK,
  the libraries and the Clojure CLI of this machine. Otherwise it has all that it
  needs, and works in any directory."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str])
  (:import [java.io File]
           [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Instant]
           [java.time.temporal ChronoUnit]
           [java.util.spi ToolProvider]))

(def ^:private entry-points
  '[parensail.main parensail.image.start parensail.image.main parensail.repl.worker parensail.protocol.acp parensail.protocol.a2a.sdk
    parensail.protocol.workspace parensail.session.owner])

(defn- delete! [path]
  (let [file (io/file path)]
    (when (.exists file) (run! io/delete-file (reverse (file-seq file))))))

(defn- tool! [name & args]
  (let [^ToolProvider tool (.orElseThrow (ToolProvider/findFirst name))]
    (when-not (zero? (.run tool System/out System/err ^"[Ljava.lang.String;" (into-array String args)))
      (throw (ex-info (str name " failed.") {})))))

(defn- revision
  "The commit of the checkout. An export has none, and must not report that of a
  repository around it."
  [checkout]
  (let [git (fn [& args] (apply sh (concat ["git" "--no-optional-locks" "--git-dir=.git" "--work-tree=."] args [:dir checkout])))
        {:keys [exit out]} (git "rev-parse" "--verify" "HEAD")]
    (when (zero? exit)
      (str (str/trim out)
           (when-not (str/blank? (:out (git "status" "--porcelain" "--untracked-files=all" "--" "deps.edn" "src" "desktop" "bin" "build.clj" "install.sh")))
             "-dirty")))))

(defn- package! [checkout]
  (.mkdirs (io/file "classes" "parensail"))
  (run! compile entry-points)
  (spit "classes/parensail/build.edn" (pr-str {:version (not-empty (System/getenv "PARENSAIL_VERSION")) :revision (revision checkout)
                                               :built-at (str (.truncatedTo (Instant/now) ChronoUnit/SECONDS))}))
  ;; Package the sources as data. As .clj files in the JAR they could load in place
  ;; of the compiled classes.
  (spit "classes/parensail/sources.edn" (pr-str ((requiring-resolve 'parensail.agent.introspection/snapshot) "src")))
  (let [src (.toPath (io/file "src"))
        data (for [^File file (file-seq (io/file "src")) :when (and (.isFile file) (not (str/ends-with? (str file) ".clj")))]
               ["-C" "src" (str (.relativize src (.toPath file)))])]
    ;; Without compression, because a launch reads it each time.
    (apply tool! "jar" "--create" "--no-compress" "--file" "parensail.jar" "-C" "classes" "." (apply concat data))))

(defn- copy-programs! [checkout]
  (.mkdirs (io/file "bin"))
  (doseq [name ["parensail" "parensail-desktop"]]
    (io/copy (io/file checkout "bin" name) (io/file "bin" name))
    (.setExecutable (io/file "bin" name) true false))
  ;; The person can need these files before the application can start.
  (doseq [^File file (file-seq (io/file "src" "parensail" "platform")) :when (and (.isFile file) (not (str/ends-with? (str file) ".clj"))
                                                                                       (not= "platform" (.getName (.getParentFile file))))
          :let [target (io/file "platform" (.getName (.getParentFile file)) (.getName file))]]
    (io/make-parents target)
    (io/copy file target)))

(defn- classpath
  "In a complete installation the libraries move with the program."
  [here? jar paths]
  (let [root (str (System/getProperty "user.dir") "/")
        libraries (for [path (str/split paths #":") :when (str/ends-with? path ".jar")]
                    (if here? path
                        (do (assert (str/starts-with? path root))
                            (subs path (count root)))))]
    (str/join ":" (cons jar libraries))))

(defn- java-arguments [here?]
  (concat (get-in (edn/read-string (slurp "deps.edn")) [:aliases :run :jvm-opts])
          (if here?
            [(str "-Dparensail.clojure=" (System/getProperty "parensail.clojure")) "-Dparensail.deps=../../deps"]
            ["-Dparensail.deps=deps"])
          ["-cp" (classpath here? "parensail.jar" (System/getProperty "java.class.path")) "clojure.main"]))

(defn- desktop! [checkout here?]
  (let [opts (get-in (edn/read-string (slurp "desktop/deps.edn")) [:aliases :run :jvm-opts])
        paths (classpath here? "desktop.jar" (str/trim (slurp "desktop/classpath")))]
    (tool! "jar" "--create" "--file" "desktop.jar"
           "-C" (str (io/file checkout "desktop/src")) "." "-C" (str (io/file checkout "desktop/resources")) ".")
    (spit "desktop.args" (str/join "\n" (map pr-str (concat opts ["-cp" paths "clojure.main"]))))
    (delete! "desktop")))

(defn- runtime!
  "The REPL is open to any code, so it gets all of Java SE. The other modules are
  for sign-ins, ZIP files and libraries."
  []
  (tool! "jlink" "--add-modules" "java.se,jdk.httpserver,jdk.unsupported,jdk.zipfs"
         "--strip-debug" "--no-header-files" "--no-man-pages" "--output" "runtime")
  "runtime")

(defn- ended?
  "Waits up to a minute for the end of a process that still writes its cache. It is
  not a child of this one, so Java does not report its end."
  [id]
  (let [alive? #(.isPresent (.filter (ProcessHandle/of id) ProcessHandle/.isAlive))]
    (loop [tries 1200]
      (cond (not (alive?)) true
            (zero? tries) false
            :else (do (Thread/sleep 50) (recur (dec tries)))))))

(defn- try!
  "Works through a trial chat, in which each process writes its cache."
  [checkout java arguments]
  (let [^File home (.toFile (Files/createTempDirectory "parensail-trial" (make-array FileAttribute 0)))
        log (io/file home "log")
        builder (doto (ProcessBuilder. ^java.util.List
                       (concat [(str java "/bin/java") "-XX:AOTCacheOutput=client.aot"] arguments
                               [(str (io/file checkout "test" "support" "trial.clj")) (System/getProperty "user.dir") (str home)]))
                  (.redirectErrorStream true)
                  (.redirectOutput (ProcessBuilder$Redirect/to log)))
        _ (doto (.environment builder) (.remove "PARENSAIL_CONFIG")
            ;; The instructions and rules of who builds this do not belong in the trial.
            (.put "HOME" (str home)) (.put "XDG_CONFIG_HOME" (str (io/file home "config"))) (.put "XDG_STATE_HOME" (str (io/file home "state"))))
        exit (.waitFor (.start builder))
        processes (io/file home "processes")]
    (when-not (and (zero? exit)
                   (every? ended? (map parse-long (re-seq #"\d+" (slurp processes))))
                   (every? #(.isFile (io/file %)) ["client.aot" "worker.aot" "image.aot"]))
      (println (slurp log))
      (throw (ex-info "The new release failed its trial chat." {})))
    (delete! home)))

(let [[checkout where] *command-line-args*
      here? (= "here" where)
      arguments (java-arguments here?)
      java (if here? (System/getProperty "java.home") (runtime!))]
  (package! checkout)
  (desktop! checkout here?)
  (copy-programs! checkout)
  (try! checkout java arguments)
  (spit "launch.args" (str/join "\n" (map pr-str (concat arguments (get-in (edn/read-string (slurp "deps.edn")) [:aliases :run :main-opts])))))
  (run! delete! (concat ["src" "classes" "clojure.jvm"] (when-not here? [".cpcache" "deps.edn" "deps/.clojure" "deps/.gitlibs"])))
  ;; Last, because this makes the directory an installation.
  (spit ".parensail-install" (str java "\n"))
  ;; The first start that uses the caches.
  (let [{:keys [exit out err]} (sh "bin/parensail" "--version")]
    (when-not (and (zero? exit) (str/blank? err))
      (delete! ".parensail-install")
      (throw (ex-info (str "The new release does not start: " out err) {})))))
(shutdown-agents)
