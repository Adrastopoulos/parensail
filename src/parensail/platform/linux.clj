(ns parensail.platform.linux
  "Bubblewrap gives a program its own file tree, processes and network. AppArmor
  protects names in it, and seccomp blocks what a file tree cannot hide."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.lang ProcessHandle]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

;; System calls

(def ^:private calls
  "The numbers of the kernel's headers: AUDIT_ARCH_* and __NR_*."
  {"amd64" {:architecture 0xC000003E :socket 41 :forbidden {:add_key 248 :request_key 249 :keyctl 250 :io_uring_setup 425}}
   "aarch64" {:architecture 0xC00000B7 :socket 198 :forbidden {:add_key 217 :request_key 218 :keyctl 219 :io_uring_setup 425}}})

(def ^:private allow 0x7FFF0000)
(def ^:private refuse "EPERM" 0x00050001)
(def ^:private end-process 0x80000000)

(defn- filter-program
  "A seccomp filter as [operation if-true if-false value] rows, in the kernel's
  classic BPF. A jump counts the rows to skip. The keyring of the user is outside
  every namespace. A Unix socket reaches any program whose socket file is
  readable, and a VM socket (40) reaches the machine's host. Socket pairs stay."
  [{:keys [architecture socket forbidden]}]
  (let [load-word 0x20 equal 0x15 at-least 0x35 return 0x06
        unless (fn [test value result] [[test 0 1 value] [return 0 0 result]])]
    (concat
     [[load-word 0 0 4] [equal 1 0 architecture] [return 0 0 end-process]
      [load-word 0 0 0]]
     ;; The x32 variant of each call has another number.
     (unless at-least 0x40000000 refuse)
     (mapcat #(unless equal % refuse) (vals forbidden))
     [[equal 1 0 socket] [return 0 0 allow]
      ;; The address family is the first argument.
      [load-word 0 0 16]]
     (unless equal 1 refuse)
     (unless equal 40 refuse)
     [[return 0 0 allow]])))

(defn- filter-bytes [rows]
  (let [buffer (.order (ByteBuffer/allocate (* 8 (count rows))) ByteOrder/LITTLE_ENDIAN)]
    (doseq [[operation if-true if-false value] rows]
      (doto buffer
        (.putShort (short operation)) (.put (byte if-true)) (.put (byte if-false)) (.putInt (unchecked-int value))))
    (.array buffer)))

(def ^:private filter-content
  (delay (filter-bytes (filter-program (or (calls (System/getProperty "os.arch"))
                                           (throw (ex-info "Parensail runs only on x86-64 and ARM64 processors on Linux." {})))))))

;; Files that a launch needs

(defonce ^:private support (atom nil))

(defn- support-files
  "The filter, and a file that nobody can read. The system can clean its
  temporary directory while this process runs."
  []
  (locking support
    (when-not (and @support (every? #(.exists ^File %) (vals @support)))
      (let [dir (.toFile (Files/createTempDirectory "parensail-sandbox" (make-array FileAttribute 0)))
            files {:filter (io/file dir "filter") :hidden (io/file dir "hidden")}]
        (io/copy @filter-content (:filter files))
        (Files/createFile (.toPath ^File (:hidden files))
                          (into-array FileAttribute [(PosixFilePermissions/asFileAttribute #{})]))
        (run! #(.deleteOnExit ^File %) [dir (:filter files) (:hidden files)])
        (reset! support files)))
    (update-vals @support str)))

;; File tree

(defn- path-of ^Path [path] (Path/of path (make-array String 0)))
(defn- below? [path directory] (.startsWith (path-of path) ^String directory))
(defn- depth [path] (.getNameCount (path-of path)))
(defn- directory? [path] (.isDirectory (io/file path)))
(defn- exists? [path] (.exists (io/file path)))

(defn- system-files
  "Installed programs, with the public settings that they read at their start."
  []
  (concat ["--ro-bind" "/usr" "/usr"]
          (mapcat (fn [path]
                    (let [file (.toPath (io/file path))]
                      (cond (Files/isSymbolicLink file) ["--symlink" (str (Files/readSymbolicLink file)) path]
                            (exists? path) ["--ro-bind" path path])))
                  ["/bin" "/sbin" "/lib" "/lib32" "/lib64" "/libx32"])
          (mapcat (fn [path] ["--ro-bind" path path])
                  (filter exists?
                          (concat ["/etc/alternatives" "/etc/group" "/etc/ld.so.cache" "/etc/localtime" "/etc/nsswitch.conf"
                                   "/etc/passwd" "/etc/ssl/certs" "/etc/ssl/openssl.cnf" "/etc/timezone"]
                                  ;; Debian keeps the settings of a JDK outside its directory.
                                  (for [^String name (.list (io/file "/etc")) :when (re-matches #"java-\d+-openjdk" name)]
                                    (str "/etc/" name)))))))

(defn- mount [access path] [(if (= :write access) "--bind" "--ro-bind") path path])

(defn- real?
  "Whether a path exists and has no link in it. Bubblewrap follows links on the
  host, and a program in another sandbox can replace a directory with one."
  [path]
  (let [file (io/file path)] (and (.exists file) (= path (.getCanonicalPath file)))))

(defn- shared-directory
  "Mounts a directory in which files can be replaced. A mounted file cannot be
  replaced, and one that does not exist cannot be mounted. So this mounts the
  directory and hides what is not granted in it. A program can create any name
  here, so nothing but grants of directories inside is mounted from it."
  [hidden grants dir]
  (concat (mount :write dir)
          (mapcat (fn [name]
                    (let [path (str dir "/" name)
                          inside (filter #(and (not= path %) (below? % path)) (keys grants))]
                      (cond (or (contains? grants path) (not (real? path))) nil
                            (directory? path) (concat ["--tmpfs" path]
                                                      (mapcat #(mount (grants %) %) inside)
                                                      ["--remount-ro" path])
                            :else ["--ro-bind" hidden path])))
                  (sort (.list (io/file dir))))))

(defn- protect
  "Mounts a directory in a writable one again as read-only. Nothing in the sandbox
  can move such a mount, but it could move a directory around it and put a link
  there for the next start. So this takes the outermost directory."
  [writable path]
  (when-let [tree (first (filter #(below? path %) writable))]
    (let [outermost (str (.resolve (path-of tree)
                                   (.getName (.relativize (path-of tree) (path-of path)) 0)))]
      (when-not (real? outermost)
        (throw (ex-info (str "The .git file of the workspace names a directory that does not exist: " path) {})))
      (mount :read outermost))))

(defn- file-tree [{:keys [root read-only? scratch write replace read executables jdk protected]}]
  (let [writable (cond-> write scratch (conj scratch) (not read-only?) (conj root))
        in-writable? (fn [path] (some #(below? path %) writable))
        shared (remove in-writable? (distinct (map #(.getParent (io/file %)) replace)))
        grants (merge (zipmap (concat read executables [jdk root]) (repeat :read))
                      (zipmap (concat writable replace) (repeat :write)))
        {in-shared true plain false} (group-by (fn [[path]] (boolean (some #(below? path %) shared))) grants)]
    (concat (mapcat (fn [[path access]]
                      (when (and (real? path) (or (= :write access) (not (in-writable? path)))) (mount access path)))
                    (sort-by (comp depth key) plain))
            (mapcat #(shared-directory (:hidden (support-files)) (into {} in-shared) %) (filter real? shared))
            (mapcat #(protect writable %) protected))))

;; Launch

(defn- command [profile arguments argv]
  ;; Java cannot give a child an open file, and Bubblewrap reads its filter from one.
  (concat ["/bin/sh" "-c" "exec 3< \"$0\" && exec \"$@\"" (:filter (support-files))
           "/usr/bin/aa-exec" "-p" profile "--"
           "/usr/bin/bwrap" "--unshare-all" "--unshare-user" "--disable-userns" "--cap-drop" "ALL" "--new-session" "--seccomp" "3"]
          (system-files) arguments
          ;; These come last, so that no path in them can come from the host.
          ["--proc" "/proc" "--dev" "/dev" "--remount-ro" "/" "--"] argv))

(defonce ^:private ready? (atom false))

(defn- check!
  "Refuses to run anything with a part of the sandbox missing."
  []
  (when-not @ready?
    (let [problem (try
                    (let [proc (.start (doto (ProcessBuilder. ^java.util.List
                                              (vec (command "parensail" [] ["/bin/sh" "-c" "! mkdir /dev/.git 2> /dev/null"])))
                                         (.redirectErrorStream true)))
                          text (slurp (.getInputStream proc))]
                      (when-not (zero? (.waitFor proc))
                        (or (not-empty (str/trim text)) "The AppArmor profile is not enforced.")))
                    (catch java.io.IOException e (ex-message e)))]
      (when problem
        (throw (ex-info (str "The sandbox cannot start. It needs Bubblewrap and Parensail's AppArmor profile. "
                             "Run install.sh, which names the command that adds them.\n" problem) {})))
      (reset! ready? true))))

(defn- confined [{:keys [protect-git? cwd argv] :as limits}]
  (check!)
  (command (if protect-git? "parensail" "parensail-cleanup") (concat (file-tree limits) ["--chdir" cwd]) argv))

(defn- program
  "Bubblewrap starts the first process of the new namespace, and that one the program."
  [^Process proc]
  (let [child (fn [^ProcessHandle handle]
                (with-open [children (.children handle)] (.orElse (.findFirst children) nil)))]
    (some-> (.toHandle proc) child child)))

(defn- inner-id
  "The last of the process numbers in each namespace, or nil after its end."
  [^ProcessHandle child]
  (try (some->> (slurp (str "/proc/" (.pid child) "/status")) (re-find #"(?m)^NSpid:.*\s(\d+)$") second parse-long)
       (catch java.io.IOException _ nil)))

(def ^:private clipboard-script
  "if [ -n \"$WAYLAND_DISPLAY\" ]; then wl-paste --type image/png; else xclip -selection clipboard -target image/png -out; fi > \"$1\"
   [ -s \"$1\" ] || rm -f \"$1\"")

(def functions
  {:confined confined
   :program program
   :inner-id inner-id
   :developer-tools (constantly nil)
   :program-directories ["/usr/local/bin" "/usr/bin" "/bin" "/usr/sbin" "/sbin"]
   :language-server-directories ["/usr/local/bin" "/usr/bin"]
   :locale "C.UTF-8"
   :shared-parent? #{"/mnt" "/media" "/home"}
   :clipboard-image (fn [file] {:argv ["/bin/sh" "-c" clipboard-script "sh" file]
                                :env ["PATH" "WAYLAND_DISPLAY" "DISPLAY" "XDG_RUNTIME_DIR" "XAUTHORITY"]})
   :open-url (fn [url] ["/usr/bin/xdg-open" url])})
