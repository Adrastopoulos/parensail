(ns parensail.repl
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str])
  (:import [java.io BufferedReader BufferedWriter Closeable File]
           [java.lang ProcessBuilder$Redirect ProcessHandle]))

(defn- canonical [path]
  (.getCanonicalPath (io/file path)))

(defn- git-bin []
  ;; /usr/bin/git is a launcher that needs access to Xcode's developer services.
  (let [{:keys [exit out]} (sh "/usr/bin/xcode-select" "-p")]
    (when (zero? exit) (canonical (io/file (str/trim out) "usr" "bin")))))

(defn- worker-command [workspace git]
  (let [jdk (canonical (System/getProperty "java.home"))
        classpath (mapv canonical (str/split (System/getProperty "java.class.path") #":"))
        readable (cond-> classpath git (conj (canonical (io/file git "git"))))
        grants (map-indexed (fn [i file]
                              (format "(allow file-read* (%s (param \"READ%d\")))"
                                      (if (.isDirectory (io/file file)) "subpath" "literal") i))
                            readable)
        profile (str (slurp (io/resource "parensail/worker.sb")) (str/join "\n" grants))]
    (concat ["/usr/bin/sandbox-exec" "-D" (str "WORKSPACE=" workspace) "-D" (str "JDK=" jdk)]
            (mapcat (fn [i file] ["-D" (str "READ" i "=" file)]) (range) readable)
            ["-p" profile (str jdk "/bin/java") "-Xmx256m" "-XX:-UsePerfData"
             "-XX:+DisableAttachMechanism" "-cp" (str/join File/pathSeparator classpath)
             "clojure.main" "-m" "parensail.worker"])))

(defrecord Worker [^Process process ^BufferedWriter input ^BufferedReader output]
  Closeable
  (close [_]
    (with-open [children (.descendants process)]
      (run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children))))
    (.destroyForcibly process)
    (.close input)
    (.close output)))

(defn start [dir]
  (let [workspace (canonical dir)
        git (git-bin)
        builder (doto (ProcessBuilder. ^java.util.List (vec (worker-command workspace git)))
                  (.directory (io/file workspace))
                  (.redirectError ProcessBuilder$Redirect/INHERIT))]
    (when (.startsWith (.toPath (io/file (canonical (System/getProperty "user.home"))))
                       (.toPath (io/file workspace)))
      (throw (ex-info "Start Parensail inside a project, not at or above your home directory." {})))
    (doto (.environment builder)
      .clear
      ;; The JDK needs HOME when the sandbox prevents a user directory lookup.
      (.put "HOME" "/var/empty")
      (.put "PATH" (str (when git (str git ":")) "/usr/bin:/bin:/usr/sbin:/sbin"))
      (.put "GIT_CONFIG_NOSYSTEM" "1")
      (.put "GIT_CONFIG_GLOBAL" "/dev/null")
      (.put "GIT_ATTR_NOSYSTEM" "1")
      (.put "GIT_OPTIONAL_LOCKS" "0")
      (.put "LANG" "en_US.UTF-8"))
    (let [proc (.start builder)]
      (->Worker proc (io/writer (.getOutputStream proc) :encoding "UTF-8")
                (io/reader (.getInputStream proc) :encoding "UTF-8")))))

(defn evaluate [{:keys [^BufferedWriter input ^BufferedReader output]} code]
  ;; Frame each cell as one form, so an incomplete cell cannot consume the next.
  (.write input (str "(clojure.core/load-string " (pr-str code) ")\n"))
  (.flush input)
  (let [line (deref (future (.readLine output)) 120000 ::timeout)]
    (cond
      (= ::timeout line) (throw (ex-info "REPL timed out; closing the session." {}))
      (nil? line) (throw (ex-info "REPL process exited." {}))
      :else (edn/read-string line))))
