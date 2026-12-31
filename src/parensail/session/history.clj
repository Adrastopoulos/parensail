(ns parensail.session.history
  "Saved sessions, in one append-only file each.

  A save appends the changed messages as a JSON array on one line, then the rest
  of the state as a JSON object on the next line. The object's :keep counts the
  earlier messages that remain. A save counts only when its object line is
  complete, so a crash loses at most the save in progress. The object is small,
  so a list of sessions reads only the end of each file. Its :context has only what
  changed there since the save before."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.session.activity :as activity]
            [parensail.session.attachment :as attachment])
  (:import [java.io BufferedReader Closeable File InputStream IOException RandomAccessFile]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption DirectoryIteratorException FileAlreadyExistsException Files LinkOption NoSuchFileException
            OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributes FileAttribute PosixFilePermissions]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- default-root []
  (let [xdg (System/getenv "XDG_STATE_HOME")]
    (io/file (if (and xdg (.isAbsolute (io/file xdg))) xdg
                 (io/file (System/getProperty "user.home") ".local" "state"))
             "parensail" "sessions")))

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- canonical ^File [workspace] (.getCanonicalFile (io/file workspace)))

(defn- digest [^File workspace]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256")
                       (.getBytes (.getPath workspace) StandardCharsets/UTF_8))))

(defn- inside? [^File file ^File dir]
  ;; Compare identity, not names: macOS can give one directory several paths.
  (let [dir (.toPath dir)]
    (when (Files/exists dir (make-array LinkOption 0))
      (some #(and (Files/exists % (make-array LinkOption 0)) (Files/isSameFile % dir))
            (take-while some? (iterate Path/.getParent (.toPath file)))))))

(defn- root
  "Returns the directory that holds the store of each workspace. Its own path can
  contain links. Nothing below it can be a link."
  ^File [{:keys [workspace state-dir]}]
  (let [dir (.getCanonicalFile (io/file (or state-dir (default-root))))
        workspace (canonical workspace)]
    ;; The sandboxed worker can change everything in the workspace.
    (when (or (inside? dir workspace) (inside? workspace dir))
      (throw (ex-info "Session storage must be outside the workspace." {})))
    dir))

(defn check-storage!
  "Throws if a worker in the workspace of settings could change saved sessions.
  Call it before an open session moves to that workspace."
  [settings]
  (root settings)
  nil)

(defn storage-directory
  "Returns the private directory of one workspace, without creating it. Throws if
  it is a link, or if a worker in the workspace could change it."
  ^File [{:keys [workspace] :as settings}]
  (let [dir (io/file (root settings) (digest (canonical workspace)))]
    (when (Files/isSymbolicLink (.toPath dir))
      (throw (ex-info (str "Session storage must be a directory, not a link: " dir) {})))
    dir))

(defn- attributes ^BasicFileAttributes [^Path path]
  ;; Another process deletes a session without a save when it closes.
  (try (Files/readAttributes path BasicFileAttributes no-follow)
       (catch NoSuchFileException _ nil)))

(defn- unreadable [dir e]
  (ex-info (str "Unable to read the saved sessions in " dir ": " e ". Check that it is a directory that you can open.") {} e))

(defn- entries
  "Returns the :file and the attributes :found of each entry of a storage directory
  whose name matches the pattern. A directory that does not exist has none. Throws
  if it cannot be read, so that nobody takes its sessions for lost."
  [^File dir pattern]
  (try (with-open [paths (Files/newDirectoryStream (.toPath dir))]
         (vec (for [^Path path paths
                    :when (re-matches pattern (str (.getFileName path)))
                    :let [found (attributes path)]
                    :when found]
                {:file (.toFile path) :found found})))
       (catch NoSuchFileException _ [])
       (catch IOException e (throw (unreadable dir e)))
       ;; The stream has its own exception for a failure after the start.
       (catch DirectoryIteratorException e (throw (unreadable dir (.getCause e))))))

(defn- stores
  "Returns the store of each workspace below root."
  [root]
  (for [{:keys [file ^BasicFileAttributes found]} (entries root #"[0-9a-f]{64}")
        :when (.isDirectory found)]
    file))

(defn- private! [^File file mode create]
  (let [permissions (PosixFilePermissions/fromString mode)
        path (.toPath file)]
    (try (create path (into-array FileAttribute [(PosixFilePermissions/asFileAttribute permissions)]))
         (catch FileAlreadyExistsException _ nil))
    (Files/setPosixFilePermissions path permissions)))

(defn- private-directory! [file]
  (private! file "rwx------" #(Files/createDirectories %1 %2)))

(defn- private-file! [file]
  (private! file "rw-------" #(Files/createFile %1 %2)))

(defn- private-store! [^File dir]
  (run! private-directory! [(.getParentFile dir) dir]))

(defn- storage-error [e]
  (ex-info (str "Unable to open session storage: " e) {} e))

(defn storage-directory!
  "Returns `storage-directory`. Creates it if necessary, for only this user."
  ^File [settings]
  (let [dir (storage-directory settings)]
    (try (private-store! dir)
         (catch IOException e (throw (storage-error e))))
    dir))

(defn shared-directory
  "The private directory above the store of every workspace, not created yet."
  ^File [{:keys [state-dir]}]
  (.getCanonicalFile (io/file (or state-dir (default-root)))))

(defn check-mount!
  "Even a read-only mount must not expose sign-ins, the tokens of open chats, or the files that name
  commands the core runs with the person's account."
  [{:keys [private-files] :as settings} path]
  (let [mount (canonical path)]
    (doseq [file (conj private-files (io/file (shared-directory settings) "credentials") (io/file (shared-directory settings) "peers"))
            :let [private (canonical file)]]
      (when (or (inside? private mount) (inside? mount private))
        (throw (ex-info "Use a narrower directory. This path includes private configuration or sign-ins." {}))))))

(defn shared-directory! ^File [settings]
  (let [dir (shared-directory settings)]
    (try (private-directory! dir)
         (catch IOException e (throw (storage-error e))))
    dir))

;; When a process closes any descriptor of a file, POSIX drops all its locks on
;; that file. So the lock is not on the session file, which `recent` reads, and
;; a second open in this process must fail before it opens the lock file.
(defonce ^:private held (atom #{}))

(defn- unlock! [file ^FileChannel lock]
  (.close lock)
  (swap! held disj file))

(defn- lock! ^FileChannel [^File file id]
  (let [in-use #(ex-info (str "Session " id " is in use.") {})
        [before] (swap-vals! held conj file)]
    (when (contains? before file) (throw (in-use)))
    (try
      (let [lock (FileChannel/open
                  (.toPath file)
                  #{StandardOpenOption/CREATE StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS}
                  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                              (PosixFilePermissions/fromString "rw-------"))]))]
        (when-not (.tryLock lock)
          (.close lock)
          (throw (in-use)))
        lock)
      (catch Throwable e (swap! held disj file) (throw e)))))

(defn- line [value]
  ;; The JSON writer escapes newlines and all non-ASCII characters.
  (str (json/write-str value) "\n"))

(defn- parse [text]
  (json/read-str text :key-fn keyword :extra-data-fn json/on-extra-throw))

(defn- committed
  "Returns text up to the end of its last complete save. A crash can leave part
  of a line, or messages without their state."
  ^String [^String text]
  (let [end (inc (.lastIndexOf text "\n"))
        start (inc (.lastIndexOf text "\n" (- end 2)))]
    (subs text 0 (if (.startsWith text "[" start) start end))))

(defn- input ^InputStream [^File file]
  (Files/newInputStream (.toPath file) no-follow))

(defn- last-record
  "Returns the state line of the last complete save, and the offset of its end."
  [^File file]
  (let [size (.length file)]
    (loop [window 4096]
      (let [offset (max 0 (- size window))
            ^String text
            (with-open [in (input file)]
              (.skipNBytes in offset)
              (committed (String. (.readNBytes in (- size offset)) StandardCharsets/US_ASCII)))
            start (inc (.lastIndexOf text "\n" (- (count text) 2)))]
        (cond
          ;; The first line in the window can be incomplete.
          (and (zero? start) (pos? offset)) (recur (* 8 window))
          (seq text) {:text (str/trim-newline (subs text start)) :end (+ offset (count text))})))))

(defn- last-state [file]
  (some-> (last-record file) :text parse))

(defn- valid-message? [{:keys [role content] :as message}]
  (and (contains? #{"user" "assistant" "tool"} role) (string? content) (attachment/valid? message)))

(defn- retain-prefix [messages kept]
  (when-not (and (integer? kept) (<= 0 kept (count messages)))
    (throw (ex-info "Invalid retained message count." {})))
  ;; A completed tool replaces a short provisional suffix. Each message can
  ;; be popped only once during replay, without copying or retaining old tails.
  (loop [v messages]
    (if (= kept (count v)) v (recur (pop v)))))

(defn- session-fields [state]
  (let [reported (into {} (filter (comp nat-int? val))
                       (when (map? (:usage state))
                         (select-keys (:usage state) [:input :output :cache-read :cache-write])))]
    (cond-> (select-keys state [:name :model :effort :pending :pending-images :interrupted?])
      (seq reported) (assoc :usage reported)
      (:activity state) (assoc :activity (activity/totals (:activity state))))))

(defn- merge-context [context change]
  (not-empty (into {} (filter (comp some? val)) (merge context change))))

(defn- context-change [before now]
  (into {} (for [k (distinct (mapcat keys [before now])) :when (not= (get before k) (get now k))]
             [k (get now k)])))

(def ^:private native
  "The metadata of `parensail.provider/complete`, which a resumed chat must send again."
  :parensail.provider/native)

(defn- restored [{turn :native :as message}]
  (cond-> (dissoc message :native)
    turn (with-meta {native (update-in turn [:source 0] keyword)})))

(defn- replay [file]
  ;; A live session only changes what follows its last complete save. So a reader
  ;; without the lock stops there. Each ASCII record ends in one LF.
  (let [end (:end (last-record file) 0)]
    (with-open [^BufferedReader in (io/reader (input file) :encoding "US-ASCII")]
      (loop [offset 0, messages [], state nil, added nil, context nil]
        (if (< offset end)
          (let [text (.readLine in)
                offset (+ offset (count text) 1)]
            (if (str/starts-with? text "[")
              ;; Don't apply a message array without its following state record.
              (recur offset messages state text context)
              (let [state (parse text)
                    prefix (retain-prefix messages (:keep state))]
                (recur offset (if added (into prefix (map restored) (parse added)) prefix) state nil
                       (merge-context context (:context state))))))
          (do
            (when-not (and (string? (:model state)) (every? valid-message? messages))
              (throw (ex-info "Unexpected session state." {})))
            {:end end :state state :snapshot (cond-> (assoc (session-fields state) :messages messages)
                                               context (assoc :context context))}))))))

(defn- recover [id file]
  (try (replay file)
       (catch Exception e
         (throw (ex-info (str "Session " id " is malformed: " file) {} e)))))

(defn- cell [{:keys [name arguments]}]
  (when (and (= name "repl") (string? arguments))
    (let [{:strs [code title]} (try (let [value (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw)]
                                      (when (map? value) value))
                                    (catch Exception _ nil))]
      (when (and (string? code) (not (str/blank? code)))
        (cond-> {:code code} (and (string? title) (not (str/blank? title))) (assoc :title title))))))

(defn round-cells
  "The REPL cells of one assistant message, in the order of the results after it.
  :failed is false for a cell that ran to its end, and absent in older sessions.
  :stopped? marks a cell that did not run, or not to its end."
  [calls results]
  (let [by-id (into {} (for [{:keys [id function]} calls :when (and (string? id) (not (str/blank? id)))]
                         [id function]))]
    (for [{:keys [tool_call_id content skipped? failed]} results
          :when (string? content)
          :let [cell (cell (get by-id tool_call_id))]
          :when cell]
      (cond-> (assoc cell :result content) skipped? (assoc :stopped? true) (some? failed) (assoc :failed failed)))))

(defn recent-cells
  "Returns up to 20 completed REPL cells in tool-result order, oldest first."
  [messages]
  ;; Walk backwards so a long session only needs its most recent rounds parsed.
  (loop [remaining (rseq messages), cells ()]
    (let [[results tail] (split-with #(= "tool" (:role %)) remaining)
          {:keys [role tool_calls]} (first tail)
          cells (if (= "assistant" role)
                  (into cells (comp (remove :stopped?) (take (- 20 (count cells))) (map #(select-keys % [:code :result])))
                        (round-cells tool_calls results))
                  cells)]
      (if (or (= 20 (count cells)) (empty? tail))
        (vec cells)
        (recur (next tail) cells)))))

(defn title
  "The name that the agent gave the chat, or the start of its first prompt."
  [{:keys [name messages pending]}]
  (let [prompt (or name (some #(when (= "user" (:role %)) (:content %)) messages) pending)
        text (-> (str (re-find #"(?s)\S.{0,200}" (str prompt)))
                 (str/replace #"[\s\p{Z}\p{C}]+" " ")
                 str/trim)
        short (re-find #".{0,60}" text)]
    (not-empty (cond-> short (not= short text) (str "…")))))

(defn- message [{:keys [tool_calls] :as message}]
  (cond-> (select-keys message [:role :content :images :context :file-preview :tool_call_id :skipped? :failed])
    (seq tool_calls)
    (assoc :tool_calls (mapv #(update (select-keys % [:id :type :function])
                                      :function select-keys [:name :arguments])
                             tool_calls))))

(defn- line-of [saved]
  (let [turn (native (meta saved))]
    (cond-> (message saved) turn (assoc :native turn))))

(defrecord Session [id workspace snapshot ^File path ^RandomAccessFile file ^File lock-path ^FileChannel lock saved]
  Closeable
  (close [_]
    (locking saved
      (when (.isOpen lock)
        ;; Nothing lists a session without a save, so nothing can wait for this lock.
        ;; Other lock files must stay: a new file would not conflict with a held lock.
        (when (zero? (:end @saved))
          (run! #(io/delete-file % true) (reverse (file-seq (io/file (.getParentFile path) (str id ".ledger")))))
          (io/delete-file path true)
          (io/delete-file lock-path true))
        (.close file)
        (unlock! lock-path lock)))))

(defn- files
  "Returns the saved sessions in stores, newest first, without reading them. With
  the `id-prefix` of a session, only those that match. The others can then have
  attributes that cannot be read."
  ([stores] (files stores ""))
  ([stores prefix]
   (let [pattern (re-pattern (str "(?=" prefix ")\\p{XDigit}{8}(?:-\\p{XDigit}{4}){3}-\\p{XDigit}{12}\\.jsonl"))]
     (sort-by (juxt (comp - :updated-at) :id :file)
              (for [dir stores
                    {:keys [^File file ^BasicFileAttributes found]} (entries dir pattern)
                    :when (and (.isRegularFile found) (pos? (.size found)))]
                {:id (str/replace (.getName file) ".jsonl" "") :file file :updated-at (.toMillis (.lastModifiedTime found))})))))

(defn- metadata [{:keys [id updated-at]} {:keys [title model interrupted?]}]
  {:id id :model model :title title :updated-at updated-at :interrupted? (boolean interrupted?)})

(defn- summary [{:keys [file]}]
  (try (last-state file)
       (catch Exception _ {:title "[unreadable session]"})))

(defn- global-metadata
  "Returns a function of a session file and its state. It adds the directory of
  the last save as :workspace. That is text for a person, never a path to open.
  Older saves have none, but the store of this workspace has a known directory.
  Without a workspace, no session is :local?."
  [{:keys [workspace]}]
  (let [here (some-> workspace canonical)
        path (some-> here File/.getPath)
        own (some-> here digest)]
    (fn [{:keys [^File file] :as session} state]
      (let [own? (= own (.getName (.getParentFile file)))
            recorded (:workspace state)
            known (cond (string? recorded) recorded own? path)]
        (assoc (metadata session state) :workspace known :local? (or own? (and (some? path) (= path known))))))))

(defn recent
  "Returns a lazy sequence of the workspace's saved sessions, newest first."
  [settings]
  (->> (files [(storage-directory settings)])
       (map #(metadata % (summary %)))
       (filter :title)))

(defn all-recent
  "Returns a lazy sequence of the saved sessions of all workspaces, newest first,
  for a person to choose from. Each also has :workspace, the last known directory
  or nil, and :local?, true if the session started or continued in this one.
  Settings without a :workspace are enough for a list outside a chat."
  [{:keys [workspace] :as settings}]
  (let [describe (global-metadata settings)
        ;; Without a workspace, no worker runs that could change the storage.
        dir (if workspace (root settings) (shared-directory settings))]
    (->> (files (stores dir))
         (map #(describe % (summary %)))
         (filter :title))))

(defn- id-prefix
  "Returns the selector in lower case if a session ID can start with it."
  [selector]
  (let [prefix (str/lower-case (str selector))
        blank "00000000-0000-0000-0000-000000000000"]
    (when (and (<= 1 (count prefix) (count blank))
               (re-matches #"[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}"
                           (str prefix (subs blank (count prefix)))))
      prefix)))

(defn- find-file [stores selector scope]
  (let [prefix (id-prefix selector)
        ;; Report a store we cannot list only if no other store has a match.
        matches (when prefix
                  (let [{readable true others false} (group-by File/.canRead stores)]
                    (or (seq (files readable prefix)) (files others prefix))))
        ids (distinct (map :id matches))]
    (cond
      (empty? matches) (throw (ex-info (str "No session" scope " matches " (pr-str selector) ".") {:not-found true}))
      (next ids) (throw (ex-info (str "More than one session matches " (pr-str selector) ". Use a longer ID: "
                                      (str/join ", " (take 5 ids))) {}))
      ;; A copied store. The copies can differ, so a person must choose.
      (next matches) (throw (ex-info (str "More than one session matches " (pr-str selector) ". Keep one of these files: "
                                          (str/join ", " (map :file matches))) {}))
      :else (first matches))))

(defn- find-anywhere [settings selector]
  (find-file (stores (root settings)) selector ""))

(defn- find-session [{:keys [global-resume?] :as settings} selector]
  (cond
    (= :latest selector) (or (first (filter (comp :title summary) (files [(storage-directory settings)])))
                             (throw (ex-info "No saved session in this workspace." {:not-found true})))
    global-resume? (find-anywhere settings selector)
    :else (find-file [(storage-directory settings)] selector " in this workspace")))

(defn locate
  "Returns the `all-recent` metadata of the one session of any workspace whose ID
  starts with selector. Takes no lock. The error has :not-found if there is none."
  [settings selector]
  (let [session (find-anywhere settings selector)]
    ((global-metadata settings) session (summary session))))

(defn read-snapshot
  "Returns the metadata of `locate` with the :messages and other state of the last
  complete save. Takes no lock and changes no file, so it also reads a session in
  use. The caller needs a person's consent: the session can be from any workspace."
  [settings selector]
  (let [{:keys [id file] :as session} (find-anywhere settings selector)
        {:keys [state snapshot]} (recover id file)]
    (merge ((global-metadata settings) session state) snapshot)))

(defn open-session
  "Opens a session for this process only, until close. A nil selector starts a
  session; :latest, an ID, or the start of an ID resumes one from the same
  workspace. With :global-resume? an ID can be from any workspace. That session
  stays in its store, and later saves record this workspace as its directory.
  :snapshot holds the last complete save of a resumed session, and :worked-in the
  directory that this save names, as text for a person. The error for a
  session that does not exist has :not-found in its data."
  ^Closeable [{:keys [workspace] :as settings} selector]
  (let [{:keys [id ^File file]} (if selector
                                  (find-session settings selector)
                                  (let [id (str (random-uuid))]
                                    {:id id :file (io/file (storage-directory settings) (str id ".jsonl"))}))
        dir (.getParentFile file)
        lock-path (io/file dir (str id ".lock"))]
    (try
      (cond
        (nil? selector) (private-store! dir)
        ;; Don't leave a lock file next to a damaged session that had none.
        (not (.exists lock-path)) (recover id file))
      (let [lock (lock! lock-path id)]
        (try
          (let [{:keys [snapshot end state]} (if selector (recover id file) {:end 0})]
            (when selector (private-store! dir))
            (run! private-file! [lock-path file])
            (assoc (->Session id (.getPath (canonical workspace)) snapshot file (RandomAccessFile. file "rw") lock-path lock
                              (volatile! {:messages (:messages snapshot) :context (:context snapshot) :end end :state state}))
                   :worked-in (:workspace state)))
          (catch Throwable e (unlock! lock-path lock) (throw e))))
      (catch IOException e
        (throw (storage-error e))))))

(defn image-directory
  "Where a session keeps the images that its messages refer to. The sessions of
  one store share it, so a fork does not copy them."
  ^File [{:keys [^File path]}]
  (io/file (.getParentFile path) "images"))

(defn write-private!
  "Writes a file of only this user, in place of an earlier one. A crash cannot
  leave part of it there."
  [^File dir name ^bytes data]
  (private-directory! dir)
  (let [permissions (PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))
        temp (Files/createTempFile (.toPath dir) ".new-" ".tmp" (into-array FileAttribute [permissions]))]
    (try (Files/write temp data (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
         (Files/move temp (.toPath (io/file dir name)) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
         (finally (Files/deleteIfExists temp)))))

(defn save-image!
  "Writes data once under its SHA-256."
  [^File dir id ^bytes data]
  (when-not (Files/exists (.toPath (io/file dir id)) no-follow)
    (try (write-private! dir id data)
         (catch IOException e
           (throw (ex-info (str "Unable to save an image: " e) {:storage true} e))))))

(defn ledger-directory
  "Where a session keeps what it has accepted and not finished yet."
  ^File [{:keys [^File path id]}]
  (io/file (.getParentFile path) (str id ".ledger")))

(defn fork-state
  "Copy only what could be recovered from a journal in the same workspace.
  A live session already owns the file lock; inactive sources are locked here."
  [{:keys [workspace] :as settings} id source]
  (when (and source (or (not= (:workspace source) workspace) (not= id (:id source))))
    (throw (ex-info "No such session in this workspace." {:not-found true})))
  (let [snapshot (or source (with-open [store (open-session (dissoc settings :global-resume?) id)]
                              (assoc (:snapshot store) :image-directory (image-directory store))))]
    (-> (select-keys snapshot [:model :effort :pending :pending-images :interrupted? :image-directory :context])
        ;; The facts at the start of a request belong to one session.
        (update :context dissoc :start :told)
        (assoc :messages (mapv #(with-meta (message %) nil) (:messages snapshot))))))

(defn- common-prefix [previous messages]
  ;; Equal lengths or a shared last message don't rule out an earlier edit.
  (if (identical? previous messages)
    (count messages)
    (let [limit (min (count previous) (count messages))]
      (loop [i 0]
        (if (and (< i limit) (= (nth previous i) (nth messages i)))
          (recur (inc i))
          i)))))

(defn save!
  "Replaces the session's saved state. Writes only the messages after the first
  one that differs from the last save. A session without a prompt has no file.
  The :workspace of a session that moved replaces the one that opened it."
  [{:keys [^RandomAccessFile file workspace saved]} {:keys [messages pending interrupted? context] :as snapshot}]
  (locking saved
    (let [{:keys [end] previous :messages known :context} @saved
          messages (if (vector? messages) messages (vec messages))
          kept (common-prefix previous messages)
          suffix (subvec messages kept)
          _ (when-not (and (string? (:model snapshot)) (every? valid-message? suffix))
              (throw (ex-info "A session needs a model, and only user, assistant and tool messages." {})))
          added (mapv line-of suffix)
          change (context-change known context)
          state (assoc (cond-> (session-fields snapshot) (seq change) (assoc :context change)) :keep kept :title (title snapshot)
                       :interrupted? (boolean interrupted?)
                       :workspace (or (:workspace snapshot) workspace))
          data (.getBytes (str (when (seq added) (line added)) (line state)) StandardCharsets/US_ASCII)]
      (when (or (pos? end) (seq messages) pending)
        ;; An interrupt would close a FileChannel. It does not affect these calls.
        (try
          (.setLength file end)
          (.seek file end)
          (.write file data)
          (.sync (.getFD file))
          (catch IOException e
            (throw (ex-info (str "Unable to save the session: " e) {:storage true} e))))
        (vreset! saved {:messages messages :context context :end (+ end (alength data)) :state state}))))
  nil)

(defn save-activity!
  "Save work that ended after the last turn. Keep the last committed conversation, not an unfinished edit."
  [{:keys [saved] :as store} activity]
  (locking saved
    (let [{:keys [state messages context]} @saved]
      (when (and state (not= (or (:activity state) {}) activity))
        (save! store (assoc state :messages messages :context context :activity activity))))))
