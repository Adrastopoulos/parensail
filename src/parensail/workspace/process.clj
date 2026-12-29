(ns parensail.workspace.process
  "Lifetime of the REPL and commands started by this client. A JVM shutdown
  signal can bypass application finally blocks. Stop writers before cleanup."
  (:require [parensail.platform :as platform]
            [parensail.security.sandbox :as sandbox]
            [parensail.workspace.scratch :as scratch])
  (:import [java.io IOException]
           [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.nio.file Files Path]
           [java.util.concurrent TimeUnit]
           [java.util.stream Stream]))

(defn started
  "When a process started. With its number this tells it from a later one."
  [pid]
  (-> (ProcessHandle/of pid) (.flatMap #(.startInstant (.info ^ProcessHandle %))) (.map str) (.orElse nil)))

(defn explain
  "An error in words for a reader."
  [^Throwable e]
  (or (when (instance? clojure.lang.ExceptionInfo e) (ex-message e)) (.getSimpleName (class e))))

(defn- end-descendants! [^ProcessHandle proc]
  (with-open [children (.descendants proc)]
    (run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children)))))

(defn end-children!
  "Kills what a sandboxed program started, but neither the program nor the
  children in keep, by the process IDs that the program sees, with all that
  these started."
  [proc keep]
  (with-open [children (or (some-> (platform/program proc) .children) (Stream/empty))]
    (doseq [^ProcessHandle child (iterator-seq (.iterator children)) :when (not (contains? keep (platform/inner-id child)))]
      (with-open [started (.descendants child)]
        ;; Parents first. A shell whose command ends would go on with its next one.
        (run! #(.destroyForcibly ^ProcessHandle %) (cons child (vec (iterator-seq (.iterator started)))))))))

(defn bounded
  "Runs f on a thread of its own and returns its value, or late after ms. Then f
  still runs. An error of f is thrown here."
  [ms f late]
  (let [done (promise)]
    (Thread/startVirtualThread (bound-fn [] (deliver done (try [(f)] (catch Throwable e [nil e])))))
    (let [[value error :as ended] (deref done ms nil)]
      (cond (nil? ended) late error (throw error) :else value))))

(defn- kill! [^Process proc]
  (when (.isAlive proc)
    (end-descendants! (.toHandle proc))
    (.destroyForcibly proc)))

(defn- stop! [^Process proc]
  (when (.isAlive proc)
    (kill! proc)
    (-> (.onExit proc) (.completeOnTimeout nil 3 TimeUnit/SECONDS) .join)))

(defn- remove-empty!
  "Most commands leave nothing in their home. This removes one directory entry
  and never opens it, so a link that a worker put there cannot redirect it."
  [path]
  (try
    (Files/deleteIfExists (Path/of path (make-array String 0)))
    true
    (catch IOException _ false)))

(defn- remove-contents! [path]
  ;; Never traverse a worker-controlled directory on the host. A second
  ;; interrupt during a stop must not abandon the sandboxed cleanup either.
  (try
    (let [builder (doto (sandbox/cleanup-command path)
                    (.redirectError ProcessBuilder$Redirect/DISCARD)
                    (.redirectOutput ProcessBuilder$Redirect/DISCARD))
          proc (.start builder)]
      (when-not (-> (.onExit proc) (.completeOnTimeout nil 10 TimeUnit/SECONDS) .join)
        (.destroyForcibly proc)))
    (catch IOException _ nil)))

(defn- remove-scratch! [path]
  ;; The directory itself can be a mount of the sandbox, which only the host can remove.
  (or (remove-empty! path)
      (do (remove-contents! path) (remove-empty! path))))

(def ^:private shutdown-limit-ms
  "The next start removes the temporary files that a slow shutdown leaves."
  5000)

(defonce ^:private owned
  (delay
    (let [live (atom {:processes #{} :paths #{}})
          shutdown (fn []
                     (let [{:keys [processes paths]} (locking live (first (reset-vals! live nil)))]
                       (run! kill! processes)
                       (run! stop! processes)
                       (run! remove-scratch! paths)
                       (scratch/release!)))]
      (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(bounded shutdown-limit-ms shutdown nil) "parensail-cleanup"))
      live)))

(defn shutting-down?
  "Whether this process ends by a signal or an exit, and its programs with it."
  []
  (and (realized? owned) (nil? @@owned)))

(defn- acquire! [kind create!]
  (let [live @owned]
    (locking live
      (when-not @live (throw (InterruptedException.)))
      (let [resource (create!)]
        (swap! live update kind conj resource)
        resource))))

(defn launch! ^Process [start!]
  (acquire! :processes start!))

(defn terminate! [proc]
  (stop! proc)
  (swap! @owned #(when % (update % :processes disj proc))))

(defonce ^:private swept
  (delay (Thread/startVirtualThread #(scratch/sweep! remove-scratch!))))

(defn scratch! []
  (let [path (acquire! :paths scratch/create!)]
    @swept
    path))

(defn clean! [scratch]
  (when (contains? (:paths @@owned) scratch)
    (if (remove-scratch! scratch)
      (swap! @owned #(when % (update % :paths disj scratch)))
      (binding [*out* *err*] (println "parensail: temporary-file cleanup failed; will retry on shutdown.")))))

(defn discard!
  "Deletes a directory that is not from scratch!, because it had to outlive this process."
  [scratch]
  (swap! @owned #(when % (update % :paths conj scratch)))
  (clean! scratch))
