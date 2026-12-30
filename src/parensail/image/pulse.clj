(ns parensail.image.pulse
  "The signs of life of the live process. They begin before the program is loaded and
  come from a thread that runs no code which a session can change."
  (:require [parensail.protocol.link :as link])
  (:import [java.lang.management ManagementFactory ThreadMXBean]
           [java.util.concurrent ArrayBlockingQueue ConcurrentHashMap]))

(def ^:private interval-ms 1000)

(defonce ^:private core (atom nil))
(defonce ^:private ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))
;; The computing time that each working thread had at its last stage.
(defonce ^:private ^ConcurrentHashMap works (ConcurrentHashMap.))
;; Whether the interface has drawn since the last sign. nil before it is open.
(defonce ^:private drawn (atom nil))
(defonce ^:private ^ArrayBlockingQueue requests (ArrayBlockingQueue. 1))

(defn- tell! [& message]
  (when-let [link @core] (apply link/tell! link message)))

(defn- computed [^Thread thread]
  (max 0 (.getThreadCpuTime threads (.threadId thread))))

(defn stage!
  "The work of this thread got further. With text, also names the stage that the
  process has reached."
  ([]
   (let [thread (Thread/currentThread)]
     (when (.containsKey works thread) (.put works thread (computed thread)))
     nil))
  ([text]
   (stage!)
   (tell! :stage text)
   nil))

(defn work
  "Runs f, whose computing time is then part of each sign. Needs a platform thread,
  because Java does not measure virtual ones."
  [f]
  (let [thread (Thread/currentThread)
        outer? (.containsKey works thread)]
    (.put works thread (computed thread))
    (try (f)
         (finally (if outer? (stage!) (.remove works thread))))))

(defn defect!
  "Tells the core about an error that no caller sees."
  [^Throwable e]
  (tell! :defect (str (.getSimpleName (class e)) ": " (ex-message e))))

(defn- daemon! [name f]
  (doto (Thread. ^Runnable f ^String name) (.setDaemon true) .start))

(defn drawing!
  "From now on the interface must draw between two signs. draw! draws one frame."
  [draw!]
  (reset! drawn true)
  (daemon! "draws-for-sign"
           #(while true
              (.take requests)
              (try (work draw!)
                   (reset! drawn true)
                   (catch Throwable e (defect! e)))))
  nil)

(defn- spent-by-thread []
  (let [own (.threadId (Thread/currentThread))]
    (into {} (for [id (.getAllThreadIds threads) :when (not= own id)]
               [id (max 0 (.getThreadCpuTime threads id))]))))

(defn- longest-work []
  (reduce (fn [longest [thread before]] (max longest (- (computed thread) before))) 0 (into [] works)))

(defn begin!
  "Starts the signs of life on this link."
  [link]
  (reset! core link)
  (daemon! "signs-of-life"
           #(loop [before {}]
              (let [now (spent-by-thread)
                    [drawn?] (swap-vals! drawn (fn [value] (when (some? value) false)))]
                (when (link/tell! link :alive {:cpu (longest-work) :drawn? drawn?
                                               :spent (reduce-kv (fn [sum id n] (+ sum (max 0 (- n (get before id 0))))) 0 now)})
                  (when (some? drawn?) (.offer requests true))
                  (Thread/sleep (long interval-ms))
                  (recur now))))))
