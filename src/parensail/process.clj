(ns parensail.process
  "Lifetime of the REPL and commands started by this client. A JVM shutdown
  signal can bypass application finally blocks. Stop writers before cleanup."
  (:require [parensail.sandbox :as sandbox])
  (:import [java.io IOException]
           [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]))

(defn- stop! [^Process proc]
  (when (.isAlive proc)
    (with-open [children (.descendants proc)]
      (run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children))))
    (.destroyForcibly proc)
    (-> (.onExit proc) (.completeOnTimeout nil 3 TimeUnit/SECONDS) .join)))

(defn- remove-scratch! [path]
  ;; Never traverse a worker-controlled directory on the host. A second
  ;; interrupt during /stop must not abandon the sandboxed cleanup either.
  (try
    (let [builder (doto (sandbox/cleanup-command path)
                    (.redirectError ProcessBuilder$Redirect/DISCARD)
                    (.redirectOutput ProcessBuilder$Redirect/DISCARD))
          proc (.start builder)]
      (if (-> (.onExit proc) (.completeOnTimeout nil 10 TimeUnit/SECONDS) .join)
        (zero? (.exitValue proc))
        (do (.destroyForcibly proc) false)))
    (catch IOException _ false)))

(defonce ^:private owned
  (delay
    (let [live (atom {:processes #{} :paths #{}})
          shutdown (fn []
                     (let [{:keys [processes paths]} (locking live (first (reset-vals! live nil)))]
                       (run! stop! processes)
                       (run! remove-scratch! paths)))]
      (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable shutdown "parensail-cleanup"))
      live)))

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

(defn scratch! []
  ;; Resolve before handing this path to a worker. It can later be a link.
  (acquire! :paths #(str (.toRealPath (Files/createTempDirectory "parensail-cmd" (make-array FileAttribute 0))
                                      (make-array LinkOption 0)))))

(defn clean! [scratch]
  (when (contains? (:paths @@owned) scratch)
    (if (remove-scratch! scratch)
      (swap! @owned #(when % (update % :paths disj scratch)))
      (binding [*out* *err*] (println "parensail: temporary-file cleanup failed; will retry on shutdown.")))))
