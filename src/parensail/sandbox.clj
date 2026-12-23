(ns parensail.sandbox
  (:require [clojure.java.io :as io]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str])
  (:import [java.io File IOException]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.file Files LinkOption Path]))

(defn- canonical [path]
  (.getCanonicalPath (io/file path)))

(defn- home ^Path []
  (.toPath (io/file (canonical (System/getProperty "user.home")))))

(defn workspace [dir]
  (let [root (.getCanonicalFile (io/file dir))]
    (when-not (.isDirectory root)
      (throw (ex-info "The workspace must be a directory." {})))
    (when (.startsWith (home) (.toPath root))
      (throw (ex-info "Start Parensail inside a project, not at or above your home directory." {})))
    (.getPath root)))

(defn- broad? [^Path path ^Path root]
  (or (<= (.getNameCount path) (if (.startsWith path "/Volumes") 2 1))
      ;; Compare identity, not names: macOS firmlinks give one directory two paths.
      (some #(Files/isSameFile path %)
            (mapcat #(take-while some? (iterate Path/.getParent %)) [(home) root]))))

(defn read-path
  "Returns the canonical path of a file or directory that a worker may be allowed to read.
  A relative path starts at the workspace, and ~/ at the user's home directory."
  [workspace path]
  (let [root (.toPath (io/file workspace))
        refuse #(throw (ex-info (str "Cannot allow reading " path ": " %) {}))
        expanded (str/replace-first path #"^~(?=/|$)" (constantly (str (home))))
        ^Path real (try (.toRealPath (.resolve root ^String expanded) (make-array LinkOption 0))
                        (catch IOException _ (refuse "it does not exist or is not accessible.")))
        file (.toFile real)]
    (when-not (or (.isFile file) (.isDirectory file))
      (refuse "it is not a regular file or directory."))
    (when-not (.canRead file)
      (refuse "you do not have permission to read it."))
    (when (broad? real root)
      (refuse "it is too broad. Name a file or directory that does not contain your home or the workspace."))
    (str real)))

(defn- git-bin []
  ;; /usr/bin/git needs a developer service unavailable to the sandbox.
  (let [{:keys [exit out]} (sh "/usr/bin/xcode-select" "-p")]
    (when (zero? exit) (canonical (io/file (str/trim out) "usr" "bin")))))

(defn- pointer
  "The canonical file named by a one-line Git metadata file, relative to its directory."
  ^File [^File dir name prefix]
  (let [file (io/file dir name)]
    (when (.isFile file)
      (let [text (str/trim-newline (slurp file))]
        (when (str/starts-with? text prefix)
          (.getCanonicalFile (.toFile (.resolve (.toPath dir) (subs text (count prefix))))))))))

(defn- shared-directory
  "The directory that a linked worktree's private metadata shares with its repository."
  ^File [^File private]
  (let [worktrees (some-> private .getParentFile)]
    (when (= "worktrees" (some-> worktrees .getName))
      (.getParentFile worktrees))))

(defn- linked-metadata
  "Metadata that Git keeps outside a linked worktree, without hooks or other worktrees."
  [^File root ^File private]
  (let [shared (shared-directory private)]
    ;; Files in the workspace are untrusted. Git's own record, outside the
    ;; workspace, must name this worktree before its .git file grants a read.
    (when (and shared
               (not (.startsWith (.toPath private) (.toPath root)))
               (= shared (pointer private "commondir" ""))
               (= (io/file root ".git") (pointer private "gitdir" "")))
      (into [private] (map #(io/file shared %))
            ["config" "info" "logs" "objects" "packed-refs" "refs" "reftable" "shallow"]))))

(defn- protected-metadata
  "The Git directory that .git names. It can be inside the workspace under another name."
  [^File root private]
  (let [shared (shared-directory private)]
    (if (and shared (not= shared root) (.startsWith (.toPath shared) (.toPath root)))
      shared
      (or private (canonical (io/file root ".git"))))))

(defn- command [root git {:keys [read-paths read-only?]}]
  (let [jdk (canonical (System/getProperty "java.home"))
        classpath (mapv canonical (str/split (System/getProperty "java.class.path") #":"))
        private (pointer (io/file root) ".git" "gitdir: ")
        readable (concat classpath
                         (when git [(canonical (io/file git "git"))])
                         (linked-metadata (io/file root) private)
                         read-paths)
        grants (map-indexed (fn [i file]
                              (format "(allow file-read* (%s (param \"READ%d\")))"
                                      (if (.isDirectory (io/file file)) "subpath" "literal") i))
                            readable)
        profile (str (slurp (io/resource "parensail/sandbox.sb"))
                     (str/join "\n" grants))]
    (concat ["/usr/bin/sandbox-exec" "-D" (str "WORKSPACE=" root) "-D" (str "JDK=" jdk)
             "-D" (str "GIT=" (protected-metadata (io/file root) private))
             "-D" (str "ACCESS=" (if read-only? "read" "write"))]
            (mapcat (fn [i file] ["-D" (str "READ" i "=" file)]) (range) readable)
            ["-p" profile (str jdk "/bin/java") "-Xmx256m" "-XX:-UsePerfData"
             "-XX:+DisableAttachMechanism" "-cp" (str/join File/pathSeparator classpath)
             "clojure.main" "-m" "parensail.repl.worker"])))

(defn launch
  "Starts a worker. The :read-paths come from read-path."
  [dir access]
  (let [root (workspace dir)
        git (git-bin)
        builder (doto (ProcessBuilder. ^java.util.List (vec (command root git access)))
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
