(ns parensail.workspace.code
  "Finds code by its meaning through language servers. A server stays for the
  session, also when the REPL restarts. It reads untrusted files, so this
  process takes only addresses from it and reads their text in the sandbox."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform :as platform]
            [parensail.platform.program :as program]
            [parensail.workspace.code.lsp :as lsp]
            [parensail.workspace.home :as home]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process]
            [parensail.workspace.project :as project]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io File IOException InputStream]
           [java.lang ProcessHandle]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute BasicFileAttributes]
           [java.util.concurrent ConcurrentHashMap]
           [java.util.concurrent.locks ReentrantLock]))

;; :host servers need the project's build tools, caches or the network.
;; :watch names other files that change what a server knows, and :root-files the
;; signs of a project's root, the best sign first.
(def ^:private defaults
  {:kotlin {:name "Kotlin" :command ["kotlin-lsp" "--stdio"] :extensions ["kt" "kts"] :host true
            :root-files ["settings.gradle.kts" "settings.gradle" "build.gradle.kts" "build.gradle" "pom.xml"]
            :watch ["java" "gradle" "toml" "properties"] :settle 2000 :open-changes? true
            ;; It is silent before it imports the project, and answers from what it has by then.
            :ready-method "intellij/ready-for-test"}
   :typescript {:name "TypeScript" :command ["typescript-language-server" "--stdio"]
                ;; Version 7 of TypeScript is a language server itself, and has no tsserver.
                :tsserver "node_modules/typescript/lib/tsserver.js" :native ["tsc" "--lsp" "--stdio"]
                :extensions ["ts" "tsx" "mts" "cts" "js" "jsx" "mjs" "cjs"]
                :root-files ["package.json" "tsconfig.json" "jsconfig.json"] :outermost? true
                :project-files ["tsconfig.json" "jsconfig.json"] :watch ["json"] :symbol-limit 256
                ;; They would fetch types from npm. Without a network, version 7 waits for that for over a minute.
                :options {:disableAutomaticTypingAcquisition true}
                :settings (zipmap ["js/ts" "typescript" "javascript"] (repeat {:disableAutomaticTypeAcquisition true}))}
   :rust {:name "Rust" :command ["rust-analyzer"] :extensions ["rs"] :host true
          :root-files ["Cargo.lock" "Cargo.toml"] :watch ["toml" "lock"] :reports-status? true :symbol-limit 128
          ;; Its own analysis finds few errors. The rest come from cargo check.
          :checks-on-save #"flycheck"}
   :python {:name "Python" :command ["pyright-langserver" "--stdio"] :extensions ["py" "pyi"]
            :root-files ["pyproject.toml" "pyrightconfig.json" "setup.py" "requirements.txt"] :watch ["toml"]
            :ready-message #"^(Found \d+|No) source file" :open-changes? true}
   :go {:name "Go" :command ["gopls"] :extensions ["go"] :root-files ["go.work" "go.mod"] :watch ["mod" "work" "sum"] :symbol-limit 100
        :options {:symbolScope "workspace" :pullDiagnostics true}}
   :clojure {:name "Clojure" :command ["clojure-lsp"] :extensions ["clj" "cljs" "cljc" "bb"]
             :root-files ["deps.edn" "project.clj" "shadow-cljs.edn" "bb.edn"] :watch ["edn"] :source-paths? true :open-changes? true
             ;; Otherwise it unpacks the sources of the JDK into its scratch directory.
             :options {:java nil}
             ;; It finds nothing at all if it cannot write its cache into this directory.
             :own-copy {:folder ".clj-kondo" :except ".cache" :option :kondo-config-dir}}})

(def ^:private language-ids
  {"tsx" "typescriptreact" "js" "javascript" "mjs" "javascript" "cjs" "javascript" "jsx" "javascriptreact"})

(defn- fail [& text] (throw (ex-info (apply str text) {})))

(defn- program-name [command] (.getName (io/file (first command))))

(defn- languages
  "The defaults with :language-servers of the user's configuration."
  [configured]
  (when-not (or (nil? configured) (map? configured)) (fail "Expected a map for :language-servers."))
  (reduce-kv
   (fn [all language {:keys [command extensions host] :as server}]
     (let [strings? #(and (vector? %) (seq %) (every? string? %))
           default (get defaults language)
           merged (merge {:name (str/capitalize (name language))} default server)]
       (when-not (and (strings? (:command merged)) (strings? (:extensions merged)) (contains? #{nil true false} host))
         (fail "Expected :command and :extensions as vectors of strings, and :host as true or false, for "
               language " in :language-servers."))
       (assoc all language
              (cond-> merged
                command (dissoc :native :tsserver)
                extensions (update :extensions (partial mapv #(str/replace % #"^\." "")))
                ;; These describe one program, not the language.
                (and default command (not= (program-name command) (program-name (:command default))))
                (dissoc :ready-message :ready-method :settings :reports-status? :symbol-limit :settle :checks-on-save :options :own-copy)))))
   defaults configured))

(defn open
  "The language servers of a session, none of them started. dirs and paths are
  atoms with the directories and read paths that the user opened."
  [{:keys [language-servers workspace dirs paths home executables event!]}]
  {:languages (languages language-servers) :workspace workspace :dirs dirs :paths paths :home home
   ;; The worker gives up on a silent call after 120 seconds.
   :patience-ms 100000 :idle-ms 300000
   :executables executables :event! event! :approved (atom #{})
   ;; Two cells that need the same server must not start two.
   :starts (ConcurrentHashMap.)
   ;; Holds nil after close!.
   :servers (atom {})})

;; Files

(defn- base-of
  "The workspace or added directory that holds this normal absolute path."
  [{:keys [workspace dirs]} path]
  (let [path (Path/of path (make-array String 0))]
    (some #(when (.startsWith path ^String %) %) (cons workspace @dirs))))

(defn- shown [{:keys [workspace]} base path]
  (if (= base workspace) (subs path (inc (count base))) path))

(defn- locate
  "Only names decide here. The sandbox then refuses a file that a link moves."
  [{:keys [workspace] :as service} path]
  (when-not (and (string? path) (not (str/blank? path)) (not (str/includes? path "\u0000")))
    (fail "Name a file, such as \"src/A.kt\"."))
  (let [file (str (.normalize (.resolve (Path/of workspace (make-array String 0)) ^String path)))
        base (base-of service file)]
    (when (or (nil? base) (= base file)) (fail "Name a file in the workspace or in an added directory."))
    {:base base :file file :path (shown service base file)}))

(defn- extension [path]
  (second (re-find #"\.([^./]+)$" path)))

(defn- language-of [{:keys [languages]} path]
  (some (fn [[_ {:keys [extensions] :as language}]] (when (some #{(extension path)} extensions) language)) languages))

(defn- inspect
  "Runs a command that can read only this base."
  [base read-stdout argv]
  (host/execute (sandbox/inspection-command base argv) {:read-stdout read-stdout} 20))

(def ^:private text-limit (* 4 1024 1024))

(defn- read-text [{:keys [base file path]}]
  (let [{:keys [exit ^bytes stdout]}
        (inspect base (fn [^InputStream in] (.readNBytes in (inc text-limit)))
                 ["/bin/sh" "-c" "test -f \"$1\" && exec /bin/cat \"$1\"" "sh" file])]
    (when (and stdout (> (alength stdout) text-limit)) (fail path " is over 4 MiB."))
    (when-not (and stdout (zero? exit)) (fail "Cannot read " path " in the workspace."))
    (String. stdout StandardCharsets/UTF_8)))

(def ^:private line-reader
  ;; Arguments are pairs of a file and its line numbers, such as 3,17.
  "BEGIN { for (i = 1; i < ARGC; i += 2) {
     n = split(ARGV[i + 1], numbers, \",\"); split(\"\", wanted); last = 0
     for (j = 1; j <= n; j++) { wanted[numbers[j]] = 1; if (numbers[j] + 0 > last) last = numbers[j] + 0 }
     for (row = 1; row <= last && (getline line < ARGV[i]) > 0; row++) if (row in wanted) print i, row, substr(line, 1, 400)
     close(ARGV[i]) } }")

(defn- read-lines
  "The trimmed text of each [file line] in one base."
  [base places]
  (let [files (vec (group-by first places))
        arguments (mapcat (fn [[file places]] [file (str/join "," (map second places))]) files)
        {:keys [stdout]} (inspect base slurp (into ["/usr/bin/awk" line-reader] arguments))]
    (into {} (for [row (some-> stdout str/split-lines)
                   :let [[_ i line text] (re-matches #"(\d+) (\d+) ?(.*)" row)]
                   :when i]
               [[(first (files (quot (parse-long i) 2))) (parse-long line)] (str/trim text)]))))

(defn- with-text
  "Adds :text to the rows whose source the sandbox can read. Of any other place,
  nothing but its address leaves this process: a server on the host can follow a link."
  [rows]
  (let [texts (into {} (for [[base rows] (group-by :base rows) :when base]
                         (read-lines base (distinct (map (juxt :file :line) rows)))))]
    (mapv (fn [{:keys [file line] :as row}]
            (if-let [text (texts [file line])]
              (assoc (dissoc row :base :file) :text (subs text 0 (min 200 (count text))))
              (select-keys row [:path :line])))
          rows)))

(defn- ancestors-of [base path]
  (take-while #(str/starts-with? % base) (rest (iterate #(.getParent (io/file %)) path))))

(defn- root-of [{:keys [root-files outermost?]} base file]
  (let [dirs (ancestors-of base file)
        holds? (fn [dir name] (.isFile (io/file dir name)))]
    (or (if outermost?
          (last (filter (fn [dir] (some #(holds? dir %) root-files)) dirs))
          (some (fn [name] (some #(when (holds? % name) %) dirs)) root-files))
        base)))

(defn- stamp [^String file]
  (try (let [attributes (Files/readAttributes (Path/of file (make-array String 0)) BasicFileAttributes
                                              ^"[Ljava.nio.file.LinkOption;" (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))]
         [(.lastModifiedTime attributes) (.size attributes) (.fileKey attributes)])
       (catch IOException _ nil)))

(defn- snapshot
  "The state on disk of each file under root that matters to the server. Git's
  ignored files are not in it."
  [{:keys [extensions watch root-files]} base root]
  (let [relevant? (into (set extensions) watch)
        root-file? (set root-files)]
    (into {} (for [path (project/candidates base)
                   :let [file (str base "/" path)]
                   :when (and (str/starts-with? file (str root "/"))
                              (or (relevant? (extension path)) (root-file? (.getName (io/file path)))))
                   :let [stamp (stamp file)]
                   :when stamp]
               [file stamp]))))

(defn- source? [{:keys [extensions]} file] (some #{(extension file)} extensions))

(defn- typical
  "A file of the directory with the most files. A tool's settings at the top of a
  project are often no part of it."
  [files]
  (->> (group-by #(.getParent (io/file %)) files) (sort-by (fn [[dir files]] [(- (count files)) dir])) first val sort first))

(defn- project-samples
  "One file of each project below the root. The TypeScript servers search only
  the projects of open files."
  [{:keys [project-files] :as language} files]
  (when project-files
    (let [projects (into #{} (comp (filter #(some #{(.getName (io/file %))} project-files)) (map #(.getParent (io/file %)))) files)
          project-of (memoize (fn project-of [^String dir]
                                (cond (nil? dir) nil (projects dir) dir :else (recur (.getParent (io/file dir))))))]
      (->> (filter #(source? language %) files)
           (group-by #(project-of (.getParent (io/file %))))
           (keep (fn [[project files]] (when project [project (typical files)])))
           (into {})))))

;; Servers

(defn- program
  "The file of a command, outside the directories that the agent can change."
  [{:keys [executables dirs workspace]} {:keys [command host] :as language} base]
  (let [wanted (first command)
        standard (platform/language-server-directories)
        path (filter #(str/starts-with? % "/") (str/split (or (System/getenv "PATH") "") #":"))
        ;; A version manager's launcher, often first on the path, cannot work in the sandbox.
        folders (if host (concat path standard) (concat standard path))
        found (if (re-find #"^~?/" wanted)
                (str/replace-first wanted #"^~" (System/getProperty "user.home"))
                (some (fn [^File file] (when (and (.isFile file) (.canExecute file)) (str file)))
                      (concat (filter #(= wanted (.getName ^File %)) (map io/file executables))
                              (map #(io/file % wanted) folders))))]
    (when-not (and found (.canExecute (io/file found)))
      (fail "No language server for " (:name language) ". Ask the user to install " (:install language wanted)
            ", or to name another one in :language-servers of the configuration."))
    (let [real (sandbox/executable base found)]
      (when (some #(.startsWith (.toPath (io/file real)) ^String %) (cons workspace @dirs))
        (fail "The program " found " is in a directory that you can change."))
      {:found found :real real})))

(defn- command-for
  "Uses TypeScript's own server for a project that has no tsserver."
  [{:keys [tsserver native] :as language} root]
  (if (and native (not (.isFile (io/file root tsserver))))
    (assoc (dissoc language :tsserver) :command native :install "typescript 7")
    language))

(defn- stop! [{:keys [connection scratch]}]
  (let [^Process proc (:process connection)]
    (if scratch
      (do (process/terminate! proc) (process/clean! scratch))
      ;; Its children can include the Gradle daemon that other programs share,
      ;; so end only the server itself.
      (do (lsp/say-goodbye! connection) (.destroyForcibly proc)))))

(def ^:private with-copy
  "Copies a directory of the project before the server starts. This runs in the sandbox,
  so a link in the project leads to nothing that the server could not read anyway."
  "from=$1 except=$2 to=$3; shift 3; mkdir -p \"$to\"
   for file in \"$from\"/* \"$from\"/.[!.]*; do
       case $file in \"$from/$except\") ;; *) if [ -e \"$file\" ]; then cp -R \"$file\" \"$to/\"; fi ;; esac
   done 2> /dev/null
   exec \"$@\"")

(defn- own-copy
  "The directory of the project that this server needs as its own, if there is one."
  [{{:keys [folder] :as copy} :own-copy} root]
  (when (and copy (.isDirectory (io/file root folder))) copy))

(defn- launch-in-sandbox! [{:keys [paths home]} language base root argv real]
  (let [scratch (process/scratch!)
        {:keys [folder except]} (own-copy language root)
        argv (cond->> argv folder (into ["/bin/sh" "-c" with-copy "sh" folder except (str (io/file scratch folder))]))]
    (try
      (home/link! home scratch)
      (let [builder (sandbox/project-command base {:read-only? true :read-paths (conj @paths real) :home home :cwd root}
                                             scratch argv)]
        (doto (.environment ^ProcessBuilder builder)
          ;; Homebrew's Node stops when it cannot read its default file.
          (.put "OPENSSL_CONF" "/dev/null")
          (.put "XDG_CACHE_HOME" scratch))
        {:process (process/launch! #(program/converse! builder)) :scratch scratch})
      (catch Exception e (process/clean! scratch) (throw e)))))

(defn- options-for
  [{:keys [source-paths? options] :as language} root files scratch]
  ;; Without a complete set of libraries, which the sandbox often lacks,
  ;; clojure-lsp does not know where the project's own sources are.
  (cond-> options
    (and scratch (own-copy language root)) (assoc (:option (own-copy language root)) (str (io/file scratch (:folder (own-copy language root)))))
    source-paths? (assoc :source-paths (->> (filter #(source? language %) files)
                                            (map #(first (str/split (subs % (inc (count root))) #"/")))
                                            distinct sort vec))))

(defn- stop-when-idle! [{:keys [servers idle-ms]} key server]
  (Thread/startVirtualThread
   (fn []
     (loop []
       (let [left (locking servers
                    (when (identical? server (get @servers key))
                      (let [{:keys [users at]} @(:use server)
                            left (- idle-ms (quot (- (System/nanoTime) at) 1000000))]
                        (cond (pos? users) idle-ms
                              (pos? left) left
                              :else (do (swap! servers dissoc key) :idle)))))]
         (cond (= :idle left) (stop! server)
               left (do (Thread/sleep (long left)) (recur))))))))

(defn- start! [{:keys [approved] :as service} approve {:keys [host ready-message] :as language} base root]
  (let [{:keys [found real]} (program service language base)
        argv (into [found] (rest (:command language)))
        files (snapshot language base root)]
    (when (and host (not (@approved [argv root])))
      (host/approve! approve {:outside-sandbox argv :cwd root :language-server (:name language)})
      (swap! approved conj [argv root]))
    (let [{:keys [process scratch]} (try (if host
                                           {:process (program/converse! (host/command root argv))}
                                           (launch-in-sandbox! service language base root argv real))
                                         (catch IOException e (fail "Unable to start " found ": " (ex-message e))))]
      {:language language :base base :root root :scratch scratch :paths @(:paths service)
       :known (atom files) :documents (atom {}) :use (atom {:users 1 :at (System/nanoTime)})
       :connection (lsp/connect process {:name (:name language) :root root :ready-message ready-message
                                         :ready-method (:ready-method language) :settings (:settings language)
                                         :parent (when host (.pid (ProcessHandle/current)))
                                         :checks-on-save (:checks-on-save language)
                                         :options (options-for language root (keys files) scratch)})})))

(defn- running!
  "The server of a key, with one more user, if it is still of use."
  [{:keys [servers paths]} key]
  (let [[server old] (locking servers
                       (when-not @servers (fail "The session is closed."))
                       (let [server (get @servers key)]
                         (cond
                           (nil? server) nil
                           ;; A sandbox cannot get another read path after its start.
                           (or (:stopped @(:state (:connection server)))
                               (and (:scratch server) (not= @paths (:paths server))))
                           (do (swap! servers dissoc key) [nil server])
                           :else (do (swap! (:use server) update :users inc) [server nil]))))]
    (when old (stop! old))
    server))

(defn- server!
  "The running server for this root, with one more user, or a new one."
  [{:keys [servers ^ConcurrentHashMap starts] :as service} approve language base root]
  (let [key [(:name language) root]
        ^ReentrantLock turn (.computeIfAbsent starts key (fn [_] (ReentrantLock.)))]
    (.lockInterruptibly turn)
    (try
      (or (running! service key)
          (let [server (start! service approve (command-for language root) base root)]
            (when-not (locking servers (when @servers (swap! servers assoc key server)))
              (stop! server)
              (fail "The session is closed."))
            (stop-when-idle! service key server)
            server))
      (finally (.unlock turn)))))

(defn revoke!
  "A permission reset also ends host servers that could run new build code."
  [{:keys [servers approved]}]
  (let [stopped (locking servers
                  (reset! approved #{})
                  (when @servers
                    (let [host (into {} (remove (comp :scratch val)) @servers)]
                      (swap! servers #(apply dissoc % (keys host)))
                      (vals host))))]
    (run! stop! stopped)))

(defn close! [{:keys [servers]}]
  (run! stop! (vals (locking servers (first (reset-vals! servers nil))))))

;; Requests

(defn- notify! [server method params] (lsp/notify! (:connection server) method params))

(defn- document [file] {:uri (lsp/uri file)})

(defn- show!
  "Gives the server the current text of a file."
  [{:keys [documents language] :as server} file text pinned?]
  (let [{:keys [version] :as old} (get @documents file)
        changed? (and old (not= text (:text old)))
        ;; clojure-lsp answers from the old text for a moment after a change, but
        ;; reads an opened document at once.
        reopen? (and changed? (:open-changes? language))
        version (cond (nil? old) 1 changed? (inc version) :else version)]
    (when reopen? (notify! server "textDocument/didClose" {:textDocument (document file)}))
    (cond
      (or (nil? old) reopen?) (notify! server "textDocument/didOpen"
                                       {:textDocument (assoc (document file) :version version :text text
                                                             :languageId (get language-ids (extension file) (str/lower-case (:name language))))})
      changed? (notify! server "textDocument/didChange"
                        {:textDocument (assoc (document file) :version version) :contentChanges [{:text text}]}))
    (swap! documents assoc file {:version version :text text :pinned? (or pinned? (:pinned? old)) :at (System/nanoTime)})))

(defn- hide! [{:keys [documents] :as server} file]
  (swap! documents dissoc file)
  (notify! server "textDocument/didClose" {:textDocument (document file)}))

(defn- synchronize!
  "Tells the server about everything that changed on disk since its last request.
  An open document hides its file, so it needs the new text itself."
  [{:keys [language base root known documents] :as server}]
  (let [files (snapshot language base root)
        old @known
        changes (concat (for [[file stamp] files :let [before (old file)] :when (not= stamp before)] [file (if before 2 1)])
                        (for [file (keys old) :when (not (contains? files file))] [file 3]))
        text #(try (read-text {:base base :file % :path %}) (catch clojure.lang.ExceptionInfo _ nil))]
    ;; Some servers take this notice up later than the next request, so they get
    ;; the text of what changed too.
    (doseq [[file _] (concat (filter #(contains? @documents (first %)) changes)
                             (when (:open-changes? language)
                               (filter #(and (source? language (first %)) (not= 3 (second %))) changes)))]
      (if-let [text (text file)] (show! server file text false) (hide! server file)))
    (when (seq changes)
      (notify! server "workspace/didChangeWatchedFiles"
               {:changes (mapv (fn [[file type]] {:uri (lsp/uri file) :type type}) changes)}))
    (let [shown (into #{} (comp (filter (comp :pinned? val)) (map key)) @documents)]
      (doseq [[project sample] (project-samples language (keys files))
              :when (not-any? #(str/starts-with? % (str project "/")) shown)]
        (when-let [text (text sample)] (show! server sample text true))))
    (doseq [[file _] (drop 100 (sort-by (comp - :at val) (remove (comp :pinned? val) @documents)))]
      (hide! server file))
    ;; Last, so that a stopped turn leaves these changes for the next request.
    (reset! known files)))

(defn- idle?
  "Whether the server knows the whole project, as far as it tells. Progress counts
  only without a clearer sign: pyright does not end the progress of closed files."
  [{:keys [language]} settle]
  (fn [{:keys [active status announced? quiet-since]}]
    (cond
      (:reports-status? language) (:quiescent status)
      (:ready-message language) announced?
      (and (:ready-method language) (not announced?)) false
      :else (and (empty? active) (> (- (System/nanoTime) quiet-since) (* 1000000 settle))))))

(defn- working [{:keys [language connection]}]
  (let [titles (remove str/blank? (vals (:active @(:state connection))))]
    (str (:name language) " is still indexing" (when (seq titles) (str " (" (str/join ", " (take 3 titles)) ")"))
         ". This answer can be incomplete. Ask again later.")))

(defn- await-idle! [{:keys [event!]} {:keys [language connection] :as server} deadline]
  (let [idle? (idle? server (:settle language 100))]
    (or (idle? @(:state connection))
        (do (when (seq (:active @(:state connection)))
              (event! {:type :status :text (str "Indexing " (:name language))}))
            (lsp/wait-for connection deadline idle?)))))

(defn- with-warning
  "Passes on what limits a server, such as libraries that it did not find."
  [{:keys [connection language]} answer]
  (let [text (:problem @(:state connection))]
    (cond-> answer
      (and text (not (:note answer)))
      (assoc :note (str "The " (:name language) " server reported: " (subs text 0 (min 500 (count text))))))))

(defn- ask!
  "Returns the :result of a request, with a :note if it can be incomplete. An
  answer from before the end of indexing is not taken as the last word."
  [service {:keys [connection language] :as server} method params deadline]
  (loop []
    (let [ready? (await-idle! service server deadline)
          {:keys [error result] :as answer} (lsp/request! connection method params (if ready? deadline (lsp/after 5000)))
          state @(:state connection)]
      (cond
        (or (nil? answer) (not ready?)) {:result result :note (working server)}
        ;; The content changed, or the server cancelled the request itself.
        (#{-32801 -32802} (:code error)) (do (Thread/sleep 200) (recur))
        (= -32601 (:code error)) (fail "The " (:name language) " server does not support this function (" method ").")
        error (fail "The " (:name language) " server: " (:message error) (some->> (:problem state) (str "\n")))
        (and (seq (:active state)) (not-any? language [:reports-status? :ready-message]) (pos? (- deadline (System/nanoTime)))) (recur)
        :else (with-warning server {:result result})))))

(defn- with-server
  "Calls f with a server that knows the current files, and the deadline. text is
  the content of file."
  [{:keys [event! patience-ms] :as service} approve language {:keys [base file]} text f]
  (let [{:keys [documents] :as server} (server! service approve language base (root-of language base file))
        deadline (lsp/after patience-ms)]
    (try
      (when-not (:capabilities @(:state (:connection server)))
        (event! {:type :status :text (str "Indexing " (:name language))}))
      (if (lsp/initialized? (:connection server) deadline)
        (do (locking documents
              (synchronize! server)
              (show! server file text false))
            (f server deadline))
        {:note (working server)})
      (finally (event! {:type :status :text "Evaluating"})
               (swap! (:use server) #(-> % (update :users dec) (assoc :at (System/nanoTime))))))))

(defn- target [service path]
  (let [place (locate service path)
        language (or (language-of service path)
                     (fail "No language server is set for " (if-let [x (extension path)] (str "." x " files") path)
                           ". The user can add one in :language-servers."))]
    (assoc place :language language :text (read-text place))))

;; Names and positions

(defn- source-lines [text] (str/split text #"\r\n|\n|\r" -1))

(defn- columns
  "Where a name starts on a line. A part of a longer name is another name."
  [language ^String line ^String wanted]
  (let [part? (if (= "Clojure" (:name language)) #"[\p{L}\p{N}_$!?*+<>='-]" #"[\p{L}\p{N}_$]")
        at? (fn [i] (and (< -1 i (count line)) (re-matches part? (str (.charAt line i)))))
        all (take-while nat-int? (rest (iterate #(.indexOf line wanted (int (inc %))) -1)))]
    (remove (fn [i] (let [end (+ i (count wanted))]
                      (or (and (at? i) (at? (dec i))) (and (at? (dec end)) (at? end)))))
            all)))

(defn- position
  "The place of a name in the units of the server. Of a.b, the name is b."
  [{:keys [language path text]} line wanted occurrence encoding]
  (when-not (and (pos-int? line) (string? wanted) (not (str/blank? wanted)) (pos-int? occurrence))
    (fail "Give a line number and the text of the name on that line."))
  (let [lines (source-lines text)
        content (get lines (dec line))
        column (when content (nth (columns language content wanted) (dec occurrence) nil))]
    (when-not column
      (let [others (take 5 (keep-indexed (fn [i text] (when (seq (columns language text wanted)) (inc i))) lines))]
        (fail (pr-str wanted) (when (> occurrence 1) (str " number " occurrence)) " is not on line " line " of " path
              (when (and content (str/includes? content wanted)) ", only inside a longer name") "."
              (when (seq others) (str " It is on " (str/join ", " others) ".")))))
    (let [last-part (count (re-find #"^.*(?:\.|/|::)(?=[^./:])" wanted))
          before (subs content 0 (+ column last-part))]
      {:line (dec line)
       :character (case encoding
                    "utf-8" (alength (.getBytes before StandardCharsets/UTF_8))
                    "utf-32" (.codePointCount before 0 (count before))
                    (count before))})))

(defn- place-of
  "The address of a Location, a LocationLink or a symbol's location."
  [service {:keys [uri targetUri range targetSelectionRange]}]
  (let [uri (str (or targetUri uri))
        file (lsp/path uri)
        base (when file (base-of service file))]
    (cond-> {:path (if base (shown service base file) (or file uri))
             :line (inc (get-in (or targetSelectionRange range) [:start :line] 0))}
      base (assoc :base base :file file))))

(defn- present?
  "A server can still know a file that was just removed."
  [{:keys [file]}]
  (or (nil? file) (.exists (io/file file))))

;; Results

(defn- page
  "The first rows from a position that fit in the output of one cell."
  [rows from]
  (let [rest-rows (drop (dec from) rows)
        ;; The worker prints 100 items and 16,384 characters.
        candidates (with-text (take 100 rest-rows))
        sizes (reductions + (map #(+ 20 (count (pr-str %))) candidates))
        n (max 1 (count (take-while #(< % 12000) sizes)))
        items (subvec candidates 0 (min n (count candidates)))
        next-row (+ from (count items))]
    (cond-> {:total (count rows) :items items}
      (<= next-row (count rows)) (assoc :next (str "Add {:from " next-row "} as the last argument.")))))

(defn- options-in [args]
  (let [options (when (map? (last args)) (last args))
        from (get options "from" 1)]
    (when-not (and (pos-int? from) (every? #{"from"} (keys options))) (fail "The only option is {:from number}."))
    [(if options (butlast args) args) from]))

(defn- finish [{:keys [result note]} from rows]
  (cond-> (page (rows result) from) note (assoc :note note)))

(defn- navigate [service approve method params args]
  (let [[[path line wanted occurrence & more] from] (options-in args)
        _ (when more (fail "Give a path, a line, a name and maybe which occurrence of it on the line."))
        {:keys [file language text] :as target} (target service path)
        ;; A wrong line needs no server.
        place (position target line wanted (or occurrence 1) nil)
        answer (with-server service approve language target text
                 (fn [{:keys [connection] :as server} deadline]
                   (let [encoding (get-in @(:state connection) [:capabilities :positionEncoding])]
                     (ask! service server method
                           (assoc params :textDocument (document file)
                                  :position (if (#{"utf-8" "utf-32"} encoding)
                                              (position target line wanted (or occurrence 1) encoding) place))
                           deadline))))]
    (finish answer from
            (fn [result]
              (->> (if (map? result) [result] result)
                   (map #(place-of service %)) (filter present?) distinct
                   (sort-by (juxt (comp not :base) :path :line)))))))

(def ^:private kinds
  {2 "module" 3 "namespace" 4 "package" 5 "class" 6 "method" 7 "property" 8 "field" 9 "constructor" 10 "enum" 11 "interface"
   12 "function" 13 "variable" 14 "constant" 19 "object" 22 "enum member" 23 "struct" 26 "type parameter"})

(defn- main-language
  "The language with the most files in the workspace, one of its files, and the
  names of the others."
  [{:keys [workspace] :as service}]
  (let [groups (->> (project/candidates workspace) (group-by #(language-of service %)))
        [[language files] & others] (sort-by (comp - count val) (dissoc groups nil))]
    (when-not language (fail "The project has no files of a language with a server."))
    (let [by-root (group-by #(root-of language workspace (str workspace "/" %)) files)]
      {:path (typical (val (apply max-key (comp count val) by-root))) :others (map (comp :name key) others)})))

(defn- symbols [service approve & args]
  (let [[[wanted path & more] from] (options-in args)
        _ (when (or more (not (string? wanted)) (str/blank? wanted)) (fail "Give a name to search and maybe a file of the language."))
        {:keys [others] main :path} (when-not path (main-language service))
        {:keys [language text] :as target} (target service (or path main))
        answer (with-server service approve language target text
                 #(ask! service %1 "workspace/symbol" {:query wanted} %2))
        lower (str/lower-case wanted)
        rank (fn [{:keys [name]}]
               (let [name (str/lower-case (str name))] (cond (= name lower) 0 (str/starts-with? name lower) 1 :else 2)))
        found (count (:result answer))]
    (cond-> (assoc (finish answer from
                           (fn [result]
                             (->> result
                                  (map #(assoc (place-of service (:location %)) :name (:name %) :kind (kinds (:kind %) "symbol")))
                                  ;; Without its name, a place outside the project says nothing.
                                  (filter #(and (:base %) (present? %)))
                                  distinct (sort-by (juxt rank :path :line)))))
                   :language (:name language))
      (seq others) (assoc :not-searched (vec others))
      (and (:symbol-limit language) (>= found (:symbol-limit language)))
      (assoc :note (str "The server stops at " found " names. Search a longer name.")))))

(defn- declarations
  "Rows of a symbol tree without what is local to a function."
  [depth symbols]
  (mapcat (fn [{:keys [kind children selectionRange location]}]
            (cons {:depth depth :line (inc (get-in (or selectionRange (:range location)) [:start :line] 0))}
                  (when-not (#{6 9 12} kind) (declarations (inc depth) children))))
          (sort-by #(get-in (or (:selectionRange %) (:range (:location %))) [:start :line] 0) symbols)))

(defn- outline [service approve & args]
  (let [[[path & more] from] (options-in args)
        _ (when more (fail "Give one path."))
        {:keys [file language text] :as target} (target service path)
        {:keys [result note]} (with-server service approve language target text
                                #(ask! service %1 "textDocument/documentSymbol" {:textDocument (document file)} %2))
        lines (source-lines text)
        rows (->> (declarations 0 result)
                  ;; Several names can share a line. One row shows them all.
                  (reduce (fn [rows row] (if (= (:line row) (:line (peek rows))) rows (conj rows row))) [])
                  (mapv (fn [{:keys [depth line]}]
                          (let [text (str/trim (get lines (dec line) ""))]
                            (str line ": " (str/join (repeat depth "  ")) (subs text 0 (min 200 (count text))))))))
        items (vec (take 100 (drop (dec from) rows)))
        ;; Without a row, reductions has one number too many.
        items (into [] (map second) (take-while #(< (first %) 12000) (map vector (reductions + (map #(+ 4 (count %)) items)) items)))
        next-row (+ from (count items))]
    (cond-> {:path (:path target) :total (count rows) :items items}
      (<= next-row (count rows)) (assoc :next (str "Add {:from " next-row "} as the last argument."))
      note (assoc :note note))))

(defn- published!
  "Waits for the diagnostics of a server that sends them on its own."
  [service {:keys [connection documents] :as server} file deadline]
  (let [ready? (await-idle! service server deadline)
        since (System/nanoTime)
        ;; The same text again under a new number makes the server check again,
        ;; because another file can have changed the result.
        version (inc (:version (get @documents file)))
        limit (min deadline (lsp/after 30000))]
    (swap! documents assoc-in [file :version] version)
    (notify! server "textDocument/didChange"
             {:textDocument (assoc (document file) :version version) :contentChanges [{:text (:text (get @documents file))}]})
    (let [current (fn [state]
                    (let [{:keys [at] :as found} (get-in state [:diagnostics file])]
                      (when (and found (> at since) (>= (or (:version found) version) version)) found)))
          ;; Some send the syntax errors first and the rest a little later.
          settled (lsp/wait-for connection limit
                                #(when-let [found (current %)]
                                   (when (> (- (System/nanoTime) (:at found)) 1000000000) found)))]
      (with-warning server
        (cond-> {:result {:items (:diagnostics (or settled (current @(:state connection))))}}
          (not (and ready? settled))
          (assoc :note (str (working server) " The server did not confirm this version of the file.")))))))

(defn- checked!
  "Adds what a check with the build tool finds to the answer. That check starts
  when a file is saved."
  [{:keys [connection language] :as server} file deadline answer]
  (let [since (System/nanoTime)
        _ (notify! server "textDocument/didSave" {:textDocument (document file)})
        done? (lsp/wait-for connection deadline
                            (fn [{:keys [ended]}]
                              (some (fn [[token at]] (and (> at since) (re-find (:checks-on-save language) (str token)))) ended)))]
    (cond-> (update-in answer [:result :items] concat (get-in @(:state connection) [:diagnostics file :diagnostics]))
      (not done?) (assoc :note (str "The build tool has not finished its check. " (working server))))))

(defn- from-tsserver
  "This server sends nothing for a file without errors, so ask it."
  [service server file deadline]
  (let [answers (mapv #(ask! service server "workspace/executeCommand"
                             {:command "typescript.tsserverRequest" :arguments [% {:file file}]} deadline)
                      ["syntacticDiagnosticsSync" "semanticDiagnosticsSync"])]
    (assoc (peek answers) :result
           {:items (for [{:keys [result]} answers, {:keys [start text category]} (:body result)]
                     {:range {:start {:line (dec (:line start))}} :message text
                      :severity (get {"error" 1 "warning" 2 "suggestion" 4} category 3)})})))

(defn- problems [service approve & args]
  (let [[[path & more] from] (options-in args)
        _ (when more (fail "Give one path."))
        {:keys [file language text] :as target} (target service path)
        answer (with-server service approve language target text
                 (fn [{:keys [connection] :as server} deadline]
                   (let [pulled? #(or (get-in % [:capabilities :diagnosticProvider])
                                      (contains? (:registered %) "textDocument/diagnostic"))]
                     (await-idle! service server deadline)
                     (cond
                       (get-in server [:language :tsserver]) (from-tsserver service server file deadline)
                       (not (pulled? @(:state connection))) (published! service server file deadline)
                       :else (cond->> (ask! service server "textDocument/diagnostic" {:textDocument (document file)} deadline)
                               (:checks-on-save language) (checked! server file deadline))))))]
    (assoc (finish answer from
                   (fn [{:keys [items]}]
                     (->> items
                          (remove #(= 4 (:severity %)))
                          (map (fn [{:keys [range severity message]}]
                                 (let [message (str message)]
                                   (assoc (select-keys target [:base :file :path]) :line (inc (get-in range [:start :line] 0))
                                          :severity (get {2 "warning" 3 "information"} severity "error")
                                          :message (subs message 0 (min 600 (count message)))))))
                          distinct (sort-by :line))))
           :path (:path target))))

(defn operations [service {:keys [approve]}]
  (let [place "path line \"name\""]
    {"code/references"
     {:example "(code/references \"src/app/order.clj\" 12 \"total\")" :usage (str "(code/references " place ") finds every use of a name by meaning, not text, with its declaration and imports. The name is"
                                                                                  " text on that line; add 2 for its second occurrence there. Returns :total and :items of :path, :line and :text. Read"
                                                                                  " :note: an answer can be incomplete.")
      :invoke (fn [& args] (navigate service approve "textDocument/references" {:context {:includeDeclaration true}} args))}
     "code/definition" {:example "(code/definition \"src/app/order.clj\" 12 \"total\")" :usage (str "(code/definition " place ") finds where a name is declared")
                        :invoke (fn [& args] (navigate service approve "textDocument/definition" {} args))}
     "code/implementations" {:example "(code/implementations \"src/app/order.clj\" 12 \"Store\")" :usage (str "(code/implementations " place ") finds what implements an interface, protocol or abstract method")
                             :invoke (fn [& args] (navigate service approve "textDocument/implementation" {} args))}
     "code/symbols" {:usage (str "(code/symbols \"Order\") finds declarations by name in the project's main language,"
                                 " (code/symbols \"Order\" path) in that of a file")
                     :invoke (partial symbols service approve)}
     "code/outline" {:usage "(code/outline path) lists the declarations of a file, indented, with line numbers"
                     :invoke (partial outline service approve)}
     "code/problems" {:usage "(code/problems path) compiler errors and warnings of a file as it is on disk now"
                      :invoke (partial problems service approve)}}))
