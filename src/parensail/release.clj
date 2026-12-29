(ns parensail.release
  "Loads another installed release into this process. Functions are vars, so what
  runs calls the new code with its next call, and defonce keeps the state.
  A release that needs other libraries or another JDK needs a new process.

  Each installation is a directory in `versions`, and the link `app` beside that
  names the current one. A process keeps a lock on each version that it uses."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.introspection :as introspection]
            [parensail.runtime :as runtime])
  (:import [java.io File StringReader]
           [java.net URL URLClassLoader]
           [java.nio.channels FileChannel]
           [java.nio.file OpenOption StandardOpenOption]
           [java.util.jar JarFile]))

(defn- read-entry [^JarFile jar name]
  (when-let [entry (.getJarEntry jar name)]
    (with-open [in (.getInputStream jar entry)] (slurp in))))

(defn- resources-of
  "A class loader that finds the application's own resources in this JAR. The one
  of the process has the JAR that it started with."
  ^ClassLoader [^File jar ^ClassLoader parent]
  (let [own (URLClassLoader. (into-array URL [(.toURL (.toURI jar))]) nil)]
    (proxy [ClassLoader] [parent]
      (getResource [name]
        (or (when (str/starts-with? name "parensail/") (.getResource own name))
            (.getResource parent name))))))

(defn- launch-files
  "What fixes the libraries, the options and the JDK of a process."
  [dir]
  (mapv #(let [file (io/file dir %)] (when (.isFile file) (slurp file))) ["launch.args" ".parensail-install" "runtime/release"]))

(defn- own-directory ^File [] (.getCanonicalFile (io/file (System/getProperty "user.dir"))))

(defn- directory
  "The installation that a new process would run."
  ^File []
  (let [own (own-directory)
        current (io/file own "../../app")]
    (if (.isFile (io/file current ".parensail-install")) (.getCanonicalFile current) own)))

(defn- lock-file ^FileChannel [dir]
  (FileChannel/open (.toPath (io/file dir "in-use"))
                    (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/READ StandardOpenOption/WRITE])))

(defonce ^{:private true :doc "The open locks by directory. They end with the process."} held (atom {}))

(defn- hold! [^File dir]
  (locking held
    (when-not (@held dir)
      (let [channel (lock-file dir)]
        (.lock channel 0 Long/MAX_VALUE true)
        (swap! held assoc dir channel)))))

(defn- unused? [dir]
  (with-open [channel (lock-file dir)]
    (some? (.tryLock channel))))

(def ^:private settled-ms 3600000)

(defn remove-unused!
  "Deletes the versions that no process runs, except the current one and the one
  of this process. An installation can still be at work on a new one."
  []
  (let [own (own-directory)
        keep? (conj (set (keys @held)) own (directory))]
    (doseq [^File dir (some-> (.getParentFile own) .listFiles)
            :when (and (= "versions" (.getName (.getParentFile dir))) (.isDirectory dir) (not (keep? dir))
                       (< (.lastModified dir) (- (System/currentTimeMillis) settled-ms))
                       (unused? dir))]
      (run! #(io/delete-file % true) (reverse (file-seq dir))))))

(defonce ^:private current (atom nil))

(defn remember!
  "Notes what this process started from, and keeps that version installed."
  []
  (when (= :installed (:mode (runtime/info)))
    (hold! (own-directory))
    (compare-and-set! current nil {:build (dissoc (runtime/info) :mode) :files (introspection/files)
                                   :directory (own-directory) :launch (launch-files (own-directory))
                                   :loader (.getContextClassLoader (Thread/currentThread))})))

(defn running [] @current)

(defn installed
  "The release that is installed now: :build, :files by path, :launch, :loader and
  its :directory."
  []
  (let [dir (directory)
        file (io/file dir "parensail.jar")]
    (when (.isFile file)
      (with-open [jar (JarFile. file)]
        (let [build (read-entry jar "parensail/build.edn")
              files (read-entry jar "parensail/sources.edn")]
          (when (and build files)
            {:build (edn/read-string build) :files (delay (edn/read-string files)) :directory dir :launch (launch-files dir)
             :loader (resources-of file (.getContextClassLoader (Thread/currentThread)))}))))))

(defn- declaration [text]
  (binding [*read-eval* false] (read-string text)))

(defn- requirements [form]
  (for [clause form :when (and (seq? clause) (= :require (first clause)))
        spec (rest clause)]
    (if (sequential? spec) (first spec) spec)))

(defn load-order
  "The namespaces of files as [name path text], each one after those it requires."
  [files]
  (let [units (into {} (for [[path text] files :let [form (declaration text)]]
                         [(second form) {:path path :text text :needs (requirements form)}]))]
    (letfn [(visit [{:keys [seen] :as state} name]
              (if (or (seen name) (not (units name)))
                state
                (let [{:keys [path text needs]} (units name)]
                  (update (reduce visit (update state :seen conj name) (sort needs))
                          :order conj [name path text]))))]
      (:order (reduce visit {:seen #{} :order []} (sort (keys units)))))))

(defn- load-files! [files wanted]
  (doseq [[name path text] (load-order files) :when (wanted name)]
    (try
      (binding [*ns* *ns* *warn-on-reflection* false]
        (Compiler/load (StringReader. text) path (.getName (io/file path))))
      (catch Throwable e
        (throw (ex-info (str name " does not load: " (ex-message (or (ex-cause e) e))) {} e))))))

(defn- names [files]
  (into #{} (map (comp second declaration val)) files))

(defn- needed
  "The loaded namespaces of a release, and what they newly require."
  [files]
  (let [names (into {} (for [[_ text] files :let [form (declaration text)]] [(second form) (requirements form)]))]
    (loop [found #{} [name & more] (filter find-ns (keys names))]
      (cond (nil? name) found
            (or (found name) (not (names name))) (recur found more)
            :else (recur (conj found name) (into more (names name)))))))

(defn- with-loader [^ClassLoader loader f]
  (let [thread (Thread/currentThread)
        before (.getContextClassLoader thread)]
    (.setContextClassLoader thread loader)
    (try (f) (finally (.setContextClassLoader thread before)))))

(defonce ^:private launched-with
  (select-keys (System/getProperties) ["java.class.path" "parensail.deps"]))

(defn- run-from!
  "Makes the processes that this one starts use the files of a version. A path of
  the launch is relative if the version has that file itself."
  [dir]
  (hold! dir)
  (doseq [[property paths] launched-with]
    (System/setProperty property (str/join File/pathSeparator
                                           (map #(if (.isAbsolute (io/file %)) % (str (io/file dir %)))
                                                (str/split paths (re-pattern File/pathSeparator))))))
  (doseq [kind ["worker" "image"]
          :let [property (str "parensail." kind "-cache")]
          :when (System/getProperty property)]
    (System/setProperty property (str (io/file dir (str kind ".aot"))))))

(defn- load-code! [{:keys [files loader directory]}]
  (some-> directory run-from!)
  (with-loader loader #(load-files! @files (needed @files))))

(defn problem
  "Why this process cannot take a release, as :text, or nil. :restart? tells that a
  new process can, and :current? that this one has it."
  [running release]
  (cond
    (or (nil? running) (nil? release)) {:text "This process did not start from an installed release." :restart? true}
    (= (:build running) (:build release)) {:text "This is the installed release already." :current? true}
    (not= (:launch running) (:launch release)) {:text "The new release needs other libraries, options or another JDK." :restart? true}
    ;; The state of a namespace would stay behind under its old name.
    (not-every? (names @(:files release)) (filter find-ns (names @(:files running))))
    {:text "The new release has another structure." :restart? true}))

(defn replace!
  "Replaces the code of this process with a release, then calls take-over! in the
  new code. If either fails, the running release is loaded again."
  [running release take-over!]
  (try
    (load-code! release)
    (take-over!)
    (reset! current release)
    (:build release)
    (catch Throwable e
      (load-code! running)
      (throw (ex-info (str "Parensail was not updated. " (ex-message e)) {} e)))))
