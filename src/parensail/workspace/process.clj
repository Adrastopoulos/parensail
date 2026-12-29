(ns parensail.workspace.process
  "Lifetime of the REPL and commands started by this client. A JVM shutdown
  signal can bypass application finally blocks. Stop writers before cleanup."
  (:require [parensail.platform :as platform]
            [parensail.platform.program :as program]
            [parensail.security.sandbox :as sandbox]
            [parensail.workspace.scratch :as scratch])
  (:import [java.io IOException]
           [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.nio.file Files Path]
           [java.util.concurrent TimeUnit]
           [java.util.stream Stream]))

(defn- start-time [pid]
  (-> (ProcessHandle/of pid) (.flatMap #(.startInstant (.info ^ProcessHandle %))) (.map str) (.orElse nil)))

(defn runs?
  "Whether the process still runs for which `platform/started` gave this text. A process
  of an older release has noted its start as a time."
  [pid started]
  (boolean (and pid started (or (= started (platform/started pid)) (= started (start-time pid))))))

(defn explain
  "An error in words for a reader."
  [^Throwable e]
  (or (when (instance? clojure.lang.ExceptionInfo e) (ex-message e)) (.getSimpleName (class e))))

(defn- offspring [^ProcessHandle proc]
  (with-open [started (.descendants proc)]
    (vec (iterator-seq (.iterator started)))))

(defn- signal!
  "Runs a command that sends a signal, which Java cannot do. A process that has ended
  does no harm."
  [command]
  (try
    (let [proc (program/start! (doto (ProcessBuilder. ^java.util.List command)
                                 (.redirectError ProcessBuilder$Redirect/DISCARD)
                                 (.redirectOutput ProcessBuilder$Redirect/DISCARD)))]
      ;; Not waitFor, because an interrupt must not leave the processes paused.
      (-> (.onExit proc) (.completeOnTimeout nil 1 TimeUnit/SECONDS) .join))
    ;; The computer can have no room for one more process. They still have to end.
    (catch IOException _ nil)))

(def ^:private pause
  "A process that is just starting another one finishes that before it stands still, and
  until then nobody can see the new one. So this waits until all of them do (T), or
  have ended (Z, or no line)."
  "kill -STOP \"$@\" 2> /dev/null
all=$(IFS=,; echo \"$*\")
for look in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20; do
  ps -o stat= -p \"$all\" | grep -qv '^[TZ]' || exit 0
  sleep 0.02
done")

(defn- freeze!
  "Pauses processes. After it, they have no children that nobody can see."
  [procs]
  (signal! (into ["/bin/sh" "-c" pause "sh"] (map #(str (.pid ^ProcessHandle %))) procs)))

(def ^:private freeze-limit
  "How many times to look for new processes. Each level of a tree needs one or two."
  20)

(defn- end-trees!
  "Kills processes with all that they started. A process that ends while it starts
  another one leaves it without a parent, where nobody finds it. So all of them
  are paused first, until no new one appears."
  [roots]
  (loop [found #{} looks freeze-limit]
    (let [fresh (into #{} (comp (mapcat #(cons % (offspring %))) (remove found)) (into (set roots) found))]
      (if (and (seq fresh) (pos? looks))
        (do (freeze! fresh) (recur (into found fresh) (dec looks)))
        (run! #(.destroyForcibly ^ProcessHandle %) (into found fresh))))))

(defn end-children!
  "Kills what a sandboxed program started, but neither the program nor the
  children in keep, by the process IDs that the program sees, with all that
  these started."
  [proc keep]
  (with-open [children (or (some-> (platform/program proc) .children) (Stream/empty))]
    (end-trees! (into [] (remove #(contains? keep (platform/inner-id %))) (iterator-seq (.iterator children))))))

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
    (end-trees! [(.toHandle proc)])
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
          proc (program/start! builder)]
      (when-not (-> (.onExit proc) (.completeOnTimeout nil 10 TimeUnit/SECONDS) .join)
        (.destroyForcibly proc)))
    (catch IOException _ nil)))

(defn- remove-scratch! [path]
  ;; The directory itself can be a mount of the sandbox, which only the host can remove.
  (or (remove-empty! path)
      (do (remove-contents! path) (remove-empty! path))))

(defn- end-group!
  "Ends what a program started and what has lost its parent since."
  [^Process proc]
  (when-let [command (platform/end-group (.pid proc))] (signal! command)))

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
                       (run! end-group! processes)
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

(defn terminate!
  "Ends a program, which can have ended by itself, with all that it started."
  [proc]
  (stop! proc)
  (end-group! proc)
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
