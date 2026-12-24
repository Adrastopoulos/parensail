(ns parensail.history
  "Saved sessions, in one append-only file each.

  A save appends the changed messages as a JSON array on one line, then the rest
  of the state as a JSON object on the next line. The object's :keep counts the
  earlier messages that remain. A save counts only when its object line is
  complete, so a crash loses at most the save in progress. The object is small,
  so a list of sessions reads only the end of each file."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.activity :as activity])
  (:import [java.io BufferedReader Closeable File IOException RandomAccessFile]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileAlreadyExistsException Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- default-root []
  (let [xdg (System/getenv "XDG_STATE_HOME")]
    (io/file (if (and xdg (.isAbsolute (io/file xdg))) xdg
                 (io/file (System/getProperty "user.home") ".local" "state"))
             "parensail" "sessions")))

(defn- store
  "Returns the directory for the sessions of one workspace, without creating it."
  ^File [{:keys [workspace state-dir]}]
  (let [root (.getCanonicalFile (io/file workspace))
        digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (.getPath root) StandardCharsets/UTF_8))
        dir (.getCanonicalFile (io/file (or state-dir (default-root))
                                        (.formatHex (HexFormat/of) digest)))]
    ;; The sandboxed worker can change everything in the workspace.
    (when (.startsWith (.toPath dir) (.toPath root))
      (throw (ex-info "Session storage must be outside the workspace." {})))
    dir))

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
      (let [lock (.getChannel (RandomAccessFile. file "rw"))]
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

(defn- last-state [^File file]
  (with-open [in (RandomAccessFile. file "r")]
    (let [size (.length in)]
      (loop [window 4096]
        (let [offset (max 0 (- size window))
              data (byte-array (- size offset))]
          (.seek in offset)
          (.readFully in data)
          (let [text (committed (String. data StandardCharsets/US_ASCII))
                start (inc (.lastIndexOf text "\n" (- (count text) 2)))]
            (cond
              ;; The first line in the window can be incomplete.
              (and (zero? start) (pos? offset)) (recur (* 8 window))
              (seq text) (parse (str/trim-newline (subs text start))))))))))

(defn- valid-message? [{:keys [role content]}]
  (and (contains? #{"user" "assistant" "tool"} role) (string? content)))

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
    (cond-> (select-keys state [:model :effort :pending :interrupted?])
      (seq reported) (assoc :usage reported)
      (:activity state) (assoc :activity (activity/totals (:activity state))))))

(defn- replay [^File file]
  ;; Each ASCII record ends in one LF. readLine also returns a torn final
  ;; line, so check its byte extent before treating it as a commit.
  (with-open [^BufferedReader in (io/reader file :encoding "US-ASCII")]
    (let [size (.length file)]
      (loop [offset 0, end 0, messages [], state nil, added nil]
        (let [text (.readLine in)
              next-offset (+ offset (count text) 1)]
          (cond
            (or (nil? text) (> next-offset size))
            (do
              (when-not (and (string? (:model state)) (every? valid-message? messages))
                (throw (ex-info "Unexpected session state." {})))
              {:end end :snapshot (assoc (session-fields state) :messages messages)})

            ;; Don't apply a message array without its following state record.
            (str/starts-with? text "[") (recur next-offset end messages state text)

            :else
            (let [state (parse text)
                  prefix (retain-prefix messages (:keep state))]
              (recur next-offset next-offset (if added (reduce conj prefix (parse added)) prefix) state nil))))))))

(defn- recover [id file]
  (try (replay file)
       (catch Exception e
         (throw (ex-info (str "Session " id " is malformed: " file) {} e)))))

(defn- cell-code [{:keys [name arguments]}]
  (when (and (= name "repl") (string? arguments))
    (let [code (try (get (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw) "code")
                    (catch Exception _ nil))]
      (when (and (string? code) (not (str/blank? code))) code))))

(defn- round-cells [calls results]
  (let [by-id (into {} (for [{:keys [id function]} calls :when (and (string? id) (not (str/blank? id)))]
                         [id function]))]
    (for [{:keys [tool_call_id content skipped?]} results
          :when (and (string? content) (not skipped?))
          :let [code (cell-code (get by-id tool_call_id))]
          :when code]
      {:code code :result content})))

(defn recent-cells
  "Returns up to 20 completed REPL cells in tool-result order, oldest first."
  [messages]
  ;; Walk backwards so a long session only needs its most recent rounds parsed.
  (loop [remaining (rseq messages), cells ()]
    (let [[results tail] (split-with #(= "tool" (:role %)) remaining)
          {:keys [role tool_calls]} (first tail)
          cells (if (= "assistant" role)
                  (into cells (take (- 20 (count cells))) (round-cells tool_calls results))
                  cells)]
      (if (or (= 20 (count cells)) (empty? tail))
        (vec cells)
        (recur (next tail) cells)))))

(defn- title [{:keys [messages pending]}]
  (let [prompt (or (some #(when (= "user" (:role %)) (:content %)) messages) pending)
        text (-> (str (re-find #"(?s)\S.{0,200}" (str prompt)))
                 (str/replace #"[\s\p{Z}\p{C}]+" " ")
                 str/trim)
        short (re-find #".{0,60}" text)]
    (not-empty (cond-> short (not= short text) (str "…")))))

(defn- message [{:keys [tool_calls] :as message}]
  (cond-> (select-keys message [:role :content :tool_call_id :skipped?])
    (seq tool_calls)
    (assoc :tool_calls (mapv #(update (select-keys % [:id :type :function])
                                      :function select-keys [:name :arguments])
                             tool_calls))))

(defrecord Session [id snapshot ^File path ^RandomAccessFile file ^File lock-path ^FileChannel lock saved]
  Closeable
  (close [_]
    (locking saved
      (when (.isOpen lock)
        ;; Nothing lists a session without a save, so nothing can wait for this lock.
        ;; Other lock files must stay: a new file would not conflict with a held lock.
        (when (zero? (:end @saved))
          (io/delete-file path true)
          (io/delete-file lock-path true))
        (.close file)
        (unlock! lock-path lock)))))

(defn- files [settings]
  (for [^File file (.listFiles (store settings))
        :let [[_ id] (re-matches #"(\p{XDigit}{8}(?:-\p{XDigit}{4}){3}-\p{XDigit}{12})\.jsonl"
                                 (.getName file))]
        :when (and id (pos? (.length file)) (not (Files/isSymbolicLink (.toPath file))))]
    {:id id :file file :updated-at (.lastModified file)}))

(defn recent
  "Returns a lazy sequence of the workspace's saved sessions, newest first."
  [settings]
  (->> (files settings)
       (sort-by :updated-at >)
       (keep (fn [{:keys [id file updated-at]}]
               (let [{:keys [title model interrupted?]}
                     (try (last-state file)
                          (catch Exception _ {:title "[unreadable session]"}))]
                 (when title
                   {:id id :model model :title title :updated-at updated-at
                    :interrupted? (boolean interrupted?)}))))))

(defn- find-id [settings selector]
  (if (= :latest selector)
    (or (:id (first (recent settings)))
        (throw (ex-info "No saved session in this workspace." {:not-found true})))
    (let [prefix (str/lower-case selector)
          [id & others] (when-not (str/blank? prefix)
                          (filter #(str/starts-with? % prefix) (map :id (files settings))))]
      (cond
        (nil? id) (throw (ex-info (str "No session in this workspace matches " (pr-str selector) ".")
                                  {:not-found true}))
        others (throw (ex-info (str "More than one session matches " (pr-str selector) ".") {}))
        :else id))))

(defn open-session
  "Opens a session for this process only, until close. A nil selector starts a
  session; :latest, an ID, or the start of an ID resumes one from the same
  workspace. :snapshot holds the last complete save of a resumed session. The
  error for a session that does not exist has :not-found in its data."
  ^Closeable [settings selector]
  (let [dir (store settings)
        id (if selector (find-id settings selector) (str (random-uuid)))
        path (io/file dir (str id ".jsonl"))
        lock-path (io/file dir (str id ".lock"))]
    (try
      (run! private-directory! [(.getParentFile dir) dir])
      (private-file! lock-path)
      (let [lock (lock! lock-path id)]
        (try
          (private-file! path)
          (let [{:keys [snapshot end]} (if selector (recover id path) {:end 0})]
            (->Session id snapshot path (RandomAccessFile. path "rw") lock-path lock
                       (volatile! {:messages (:messages snapshot) :end end})))
          (catch Throwable e (unlock! lock-path lock) (throw e))))
      (catch IOException e
        (throw (ex-info (str "Unable to open session storage: " e) {} e))))))

(defn fork-state
  "Copy only what could be recovered from a journal in the same workspace.
  A live session already owns the file lock; inactive sources are locked here."
  [{:keys [workspace] :as settings} id source]
  (when (and source (or (not= (:workspace source) workspace) (not= id (:id source))))
    (throw (ex-info "No such session in this workspace." {:not-found true})))
  (let [snapshot (or source (with-open [store (open-session settings id)] (:snapshot store)))]
    (-> (select-keys snapshot [:model :effort :pending :interrupted?])
        (assoc :messages (if source (mapv #(with-meta (message %) nil) (:messages source))
                             (:messages snapshot))))))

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
  one that differs from the last save. A session without a prompt has no file."
  [{:keys [^RandomAccessFile file saved]} {:keys [messages pending interrupted?] :as snapshot}]
  (locking saved
    (let [{:keys [end] previous :messages} @saved
          messages (if (vector? messages) messages (vec messages))
          kept (common-prefix previous messages)
          suffix (subvec messages kept)
          _ (when-not (and (string? (:model snapshot)) (every? valid-message? suffix))
              (throw (ex-info "A session needs a model, and only user, assistant and tool messages." {})))
          added (mapv message suffix)
          state (assoc (session-fields snapshot) :keep kept :title (title snapshot)
                       :interrupted? (boolean interrupted?))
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
        (vreset! saved {:messages messages :end (+ end (alength data))}))))
  nil)
