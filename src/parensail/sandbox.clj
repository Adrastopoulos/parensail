(ns parensail.sandbox
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str])
  (:import [java.io File]
           [java.lang ProcessBuilder$Redirect]))

(defn- canonical [path]
  (.getCanonicalPath (io/file path)))

(defn workspace [dir]
  (let [root (.getCanonicalFile (io/file dir))
        home (.getCanonicalFile (io/file (System/getProperty "user.home")))]
    (when-not (.isDirectory root)
      (throw (ex-info "The workspace must be a directory." {})))
    (when (.startsWith (.toPath home) (.toPath root))
      (throw (ex-info "Start Parensail inside a project, not at or above your home directory." {})))
    (.getPath root)))

(defn- git-bin []
  ;; /usr/bin/git needs a developer service unavailable to the sandbox.
  (let [{:keys [exit out]} (sh "/usr/bin/xcode-select" "-p")]
    (when (zero? exit) (canonical (io/file (str/trim out) "usr" "bin")))))

(defn- command [root git read-only?]
  (let [jdk (canonical (System/getProperty "java.home"))
        classpath (mapv canonical (str/split (System/getProperty "java.class.path") #":"))
        readable (cond-> classpath git (conj (canonical (io/file git "git"))))
        grants (map-indexed (fn [i file]
                              (format "(allow file-read* (%s (param \"READ%d\")))"
                                      (if (.isDirectory (io/file file)) "subpath" "literal") i))
                            readable)
        profile (str (slurp (io/resource "parensail/sandbox.sb"))
                     (str/join "\n" grants))]
    (concat ["/usr/bin/sandbox-exec" "-D" (str "WORKSPACE=" root) "-D" (str "JDK=" jdk)
             "-D" (str "ACCESS=" (if read-only? "read" "write"))]
            (mapcat (fn [i file] ["-D" (str "READ" i "=" file)]) (range) readable)
            ["-p" profile (str jdk "/bin/java") "-Xmx256m" "-XX:-UsePerfData"
             "-XX:+DisableAttachMechanism" "-cp" (str/join File/pathSeparator classpath)
             "clojure.main" "-m" "parensail.repl.worker"])))

(defn launch [dir read-only?]
  (let [root (workspace dir)
        git (git-bin)
        builder (doto (ProcessBuilder. ^java.util.List (vec (command root git read-only?)))
                  (.directory (io/file root))
                  (.redirectError ProcessBuilder$Redirect/INHERIT))]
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
    (.start builder)))
