(ns parensail.security.sandbox
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File IOException]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.file Files LinkOption Path]))

(defn- canonical [path]
  (.getCanonicalPath (io/file path)))

(defn- home ^Path []
  (.toPath (io/file (canonical (System/getProperty "user.home")))))

(defn contains-home?
  "The caller can start here, but a worker must never mount this tree. macOS
  firmlinks can give a directory more than one canonical pathname."
  [dir]
  (let [path (.toPath (io/file dir))]
    (boolean (some #(Files/isSameFile path ^Path %)
                   (take-while some? (iterate Path/.getParent (home)))))))

(defn workspace [dir]
  (let [root (.getCanonicalFile (io/file dir))]
    (when-not (.isDirectory root)
      (throw (ex-info "The workspace must be a directory." {})))
    (when (contains-home? root)
      (throw (ex-info "That would expose your home directory. Choose a narrower workspace." {})))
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

(defn executable
  "Validate a user-nominated executable outside the workspace. Returns its real path."
  [dir path]
  (when-not (and (string? path) (not (str/includes? path ":")) (not (str/includes? path "\u0000"))
                 (or (str/starts-with? path "/") (str/starts-with? path "~/")))
    (throw (ex-info "Expected an absolute or ~/ executable path without colons." {})))
  (let [root (workspace dir)
        real (read-path root path)
        file (io/file real)]
    (when (or (str/includes? real ":") (.startsWith (.toPath file) ^String root)
              (not (.isFile file)) (not (.canExecute file)))
      (throw (ex-info "Expected an executable file outside the workspace without colons." {})))
    real))

(defn- developer-tools
  "The platform's Git and Python. Their /usr/bin stubs need a developer service
  unavailable to the sandbox."
  []
  ;; Every workspace shares this one lookup. Cancelling a status read must
  ;; not cache InterruptedException in the delay, or poison future launches.
  (let [proc (.start (doto (ProcessBuilder. ^java.util.List ["/usr/bin/xcode-select" "-p"])
                       (.redirectError ProcessBuilder$Redirect/DISCARD)))]
    (when (zero? (.exitValue (.join (.onExit proc))))
      (let [root (str/trim (slurp (.getInputStream proc)))
            python (io/file root "Library/Frameworks/Python3.framework/Versions/Current")]
        {:bin (canonical (io/file root "usr/bin"))
         :readable (cond-> [(canonical (io/file root "usr/bin/git"))]
                     (.isDirectory python) (conj (canonical python)))}))))

(defn- prepared-dependencies
  "The directory where the installer keeps libraries for offline Clojure commands."
  []
  (when-let [dir (System/getProperty "parensail.deps")]
    (when (.isDirectory (io/file dir)) (canonical dir))))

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

(defn- in-git-directory?
  "Whether the protection rules recognize this path as repository metadata by its name."
  [path]
  (some #(.equalsIgnoreCase ".git" (str %)) (.toPath (io/file path))))

(defn- linked-metadata
  "Metadata that Git keeps outside a linked worktree, without other worktrees. A
  commit in the worktree runs the shared hooks, and writes only what is in :write."
  [^File root ^File private]
  (let [shared (shared-directory private)]
    ;; Files in the workspace are untrusted. Git's own record, outside the
    ;; workspace, must name this worktree before its .git file grants a read.
    (when (and shared
               (not (.startsWith (.toPath private) (.toPath root)))
               (= shared (pointer private "commondir" ""))
               (= (io/file root ".git") (pointer private "gitdir" "")))
      {:read (into [private] (map #(io/file shared %))
                   ["config" "hooks" "info" "logs" "objects" "packed-refs" "refs" "reftable" "shallow"])
       :write (when (in-git-directory? shared)
                (into [private] (map #(io/file shared %))
                      ["logs" "objects" "refs" "packed-refs" "packed-refs.lock" "packed-refs.new"]))})))

(defn- protected-metadata
  "The Git directory that .git names. It can be inside the workspace under another name."
  [^File root private]
  (let [shared (shared-directory private)]
    (if (and shared (not= shared root) (.startsWith (.toPath shared) (.toPath root)))
      shared
      (or private (canonical (io/file root ".git"))))))

(def ^:private jdk (canonical (System/getProperty "java.home")))
(def ^:private classpath (mapv canonical (str/split (System/getProperty "java.class.path") #":")))
(def ^:private developer (delay (developer-tools)))
(def ^:private profile-source (slurp (io/resource "parensail/sandbox.sb")))
(def ^:private protection (slurp (io/resource "parensail/protect.sb")))

(defn- with-libraries
  "Access to the files that Clojure programs need, for the worker and project commands."
  [access]
  ;; Only the launcher chooses the Clojure distribution and prepared libraries. A
  ;; project or tool request must never nominate a directory for an implicit grant.
  (update (assoc access :project-runtime? true) :read-paths
          #(concat classpath
                   (some-> (prepared-dependencies) list)
                   (when-let [cli (System/getProperty "parensail.clojure")]
                     (map (partial io/file cli)
                          ["bin/clojure" "deps.edn" "tools.edn" "example-deps.edn" "libexec"]))
                   %)))

(defn- builder
  "git comes from parensail.workspace.git/open: :env, a :read directory, and a :socket that
  signs commits. home comes from parensail.workspace.home/locate. dirs are other directories
  that the user opened for writing, and cwd one of them to run in."
  [root {:keys [read-paths read-only? executables git home dirs cwd cleanup? project-runtime?]} scratch argv]
  (let [cli (System/getProperty "parensail.clojure")
        tools @developer
        executables (when-not read-only? executables)
        git (when-not read-only? git)
        private (pointer (io/file root) ".git" "gitdir: ")
        linked (linked-metadata (io/file root) private)
        dirs (when-not read-only? dirs)
        other (map #(linked-metadata (io/file %) (pointer (io/file %) ".git" "gitdir: ")) dirs)
        ;; A repository under another name has no path that the protection rules know.
        unnamed (vec (remove in-git-directory?
                             (cons (protected-metadata (io/file root) private)
                                   (map #(protected-metadata (io/file %) (pointer (io/file %) ".git" "gitdir: ")) dirs))))
        readable (concat (:readable tools)
                         (:read linked)
                         (mapcat :read other)
                         (some-> (:read git) list)
                         (map second home)
                         read-paths)
        writable (vec (when-not read-only? (concat dirs (:write linked) (mapcat :write other))))
        ;; Executables are always literal grants, never directory subpaths.
        readable-count (count readable)
        files (concat readable executables)
        bins (concat [(str jdk "/bin")]
                     (when cli [(str cli "/bin")])
                     (some-> (:bin tools) list)
                     ["/usr/bin" "/bin" "/usr/sbin" "/sbin" "/opt/homebrew/bin" "/usr/local/bin"]
                     (when scratch
                       (keep (fn [[relative target]]
                               (cond (.isFile (io/file target)) (.getParent (io/file scratch relative))
                                     (.isDirectory (io/file target "bin")) (str (io/file scratch relative "bin"))))
                             home))
                     (map #(.getParent (io/file %)) executables))
        grants (map-indexed (fn [i file]
                              (format "(allow file-read* (%s (param \"READ%d\")))"
                                      (if (and (< i readable-count) (.isDirectory (io/file file)))
                                        "subpath" "literal") i))
                            files)
        profile (str profile-source (str/join "\n" grants)
                     ;; Node loads its linked OpenSSL version's public config at startup.
                     ;; Permit that file, not Homebrew's etc/ directory or adjacent keys.
                     (when project-runtime? "\n(allow file-read* (regex #\"^/opt/homebrew/etc/openssl(@[0-9.]+)?/openssl\\.cnf$\"))")
                     (when scratch "\n(allow file-read* file-write* (subpath (param \"SCRATCH\")))")
                     (apply str (map #(format "\n(allow file-read* file-write* (subpath (param \"WRITE%d\")))" %)
                                     (range (count writable))))
                     (when (:socket git) "\n(allow network-outbound (literal (param \"SOCKET\")))")
                     (when-not cleanup? protection)
                     (apply str (map #(format "(deny file-write* (subpath (param \"GIT%d\")))" %) (range (count unnamed)))))
        command (concat ["/usr/bin/sandbox-exec" "-D" (str "WORKSPACE=" root) "-D" (str "JDK=" jdk)
                         "-D" (str "ACCESS=" (if read-only? "read" "write"))]
                        (mapcat (fn [i dir] ["-D" (str "GIT" i "=" dir)]) (range) unnamed)
                        (when scratch ["-D" (str "SCRATCH=" scratch)])
                        (when (:socket git) ["-D" (str "SOCKET=" (:socket git))])
                        (mapcat (fn [i file] ["-D" (str "WRITE" i "=" file)]) (range) writable)
                        (mapcat (fn [i file] ["-D" (str "READ" i "=" file)]) (range) files)
                        ["-p" profile "--"] argv)
        builder (doto (ProcessBuilder. ^java.util.List (vec command)) (.directory (io/file (or cwd root))))]
    (doto (.environment builder)
      .clear
      (.put "HOME" (or scratch "/var/empty"))
      (.put "JAVA_HOME" jdk)
      (.put "PATH" (str/join File/pathSeparator (distinct bins)))
      (.put "GIT_CONFIG_NOSYSTEM" "1")
      (.put "GIT_CONFIG_GLOBAL" "/dev/null")
      (.put "GIT_ATTR_NOSYSTEM" "1")
      (.put "GIT_OPTIONAL_LOCKS" "0")
      (.put "LANG" "en_US.UTF-8"))
    (when scratch (.put (.environment builder) "TMPDIR" scratch))
    (.putAll (.environment builder) (or (:env git) {}))
    builder))

(defn- resolver-options!
  "Options that make the Clojure CLI resolve libraries from the prepared directory.
  They do not reach the program that the CLI starts."
  [scratch deps]
  (let [home (str "-Duser.home=" deps)
        ;; Maven would write locks and a daily repository index there.
        options ["-Daether.syncContext.named.factory=noop"
                 "-Daether.remoteRepositoryFilter.prefixes=false"]]
    ;; The CLI splits its variable at spaces and expands wildcards, but Java also
    ;; reads options from a file. Without the file, an unused home stays empty.
    (if (re-matches #"[\w/.-]+" deps)
      (str/join " " (cons home options))
      (let [file (io/file scratch "clojure.jvm")]
        (spit file (str/join "\n" (cons (str "\"" home "\"") options)))
        (str "@" file)))))

(defn project-command
  "A command with a new, empty scratch directory for its home. The path must be canonical."
  [dir access scratch argv]
  (let [^ProcessBuilder command (builder (workspace dir) (with-libraries access) scratch argv)]
    (when-let [deps (prepared-dependencies)]
      (.put (.environment command) "CLJ_JVM_OPTS" (resolver-options! scratch deps)))
    command))

(defn inspection-command
  "A built-in command that only reads the workspace. It has no writable directory,
  and no access to libraries or to the paths that the user allowed for the session."
  [dir argv]
  (builder (workspace dir) {:read-only? true} nil argv))

(defn cleanup-command
  "Removes a scratch directory after its command. A process that outlives the command
  can replace a directory with a link at any time, so the host must not do this itself."
  [scratch]
  ;; The user's worktree can be moved or removed while a session is open.
  ;; The JDK is already a trusted read-only mount, independent of the project.
  ;; Only this directory is writable. It can hold the worktree of an agent,
  ;; whose .git file must go too.
  (builder jdk {:read-only? true :cleanup? true} scratch
           ["/bin/sh" "-c" "chmod -R u+rwx \"$HOME\"; rm -rf \"$HOME\""]))

(defn launch-image
  "Starts the live image. It can read only the application and the JDK. It has no
  workspace, credentials, writable directory or network."
  ^Process []
  (let [cache (System/getProperty "parensail.image-cache")
        command (concat [(str jdk "/bin/java") "-Xmx256m" "-XX:-UsePerfData" "-XX:+DisableAttachMechanism"
                         (str "-Dparensail.home=" (System/getProperty "user.home"))]
                        (when cache ["-Xlog:all=off:stdout" "-Xlog:all=off:stderr" (str "-XX:AOTCache=" cache)])
                        ["-cp" (str/join File/pathSeparator classpath) "clojure.main" "-m" "parensail.image.main"])]
    (.start ^ProcessBuilder (builder jdk {:read-only? true :read-paths (cond-> classpath cache (conj cache))} nil command))))

(defn launch
  "Starts a worker. Validate :read-paths with read-path and :executables with executable."
  [dir access]
  (let [cache (System/getProperty "parensail.worker-cache")
        access (cond-> access cache (update :read-paths conj cache))
        command (concat [(str jdk "/bin/java") "-Xmx256m" "-XX:-UsePerfData" "-XX:+DisableAttachMechanism"]
                        (when cache ["-Xlog:all=off:stdout" "-Xlog:all=warning:stderr" (str "-XX:AOTCache=" cache)])
                        (when-let [dir (:worker-scratch access)] [(str "-Djava.io.tmpdir=" dir)])
                        (when (seq (:dirs access)) [(str "-Dparensail.dirs=" (str/join ":" (:dirs access)))])
                        ["-cp" (str/join File/pathSeparator classpath) "clojure.main" "-m" "parensail.repl.worker"])]
    (-> (builder (workspace dir) (with-libraries access) (:worker-scratch access) command)
        (.redirectError ProcessBuilder$Redirect/INHERIT)
        .start)))
