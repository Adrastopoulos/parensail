(ns parensail.repl.shell
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [parensail.platform.program :as program]
            [parensail.workspace.failure :as failure])
  (:import [java.io ByteArrayOutputStream File FileInputStream FileNotFoundException IOException InputStream OutputStream]
           [java.nio.charset Charset]))

(def ^:dynamic *check!* nil)
(def ^:dynamic *start!*
  "Starts a process builder, so that a stop of the cell can end its commands."
  program/converse!)

(def ^:dynamic *go-on!*
  "Throws if the cell was stopped. A command that the stop ended has an exit code
  like any other, and code after it must not take that for a result."
  (constantly nil))

(def ^:dynamic *returned!*
  "Gets the result of each command that the cell itself has to look at, and its arguments."
  (constantly nil))

(defn- drain [^InputStream stream encoding]
  (with-open [in stream, out (ByteArrayOutputStream.)]
    (io/copy in out)
    (if (= :bytes encoding) (.toByteArray out) (.toString out (Charset/forName encoding)))))

(defn- builder ^ProcessBuilder [command dir env]
  (let [builder (ProcessBuilder. ^java.util.List command)]
    (when dir (.directory builder (io/as-file dir)))
    (when env
      (doto (.environment builder) .clear
            (.putAll (if (map? env)
                       (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k)) (str v)])) env)
                       (into {} (map #(vec (.split ^String % "=" 2))) env)))))
    builder))

(defn- unreadable
  "The error for the input of a command that could not be read."
  [in ^Exception e]
  (let [file (when (instance? File in) (.getAbsolutePath ^File in))
        reason (or (ex-message e) (str (class e)))
        ;; Java writes the path and then the reason of the system in parentheses.
        reason (or (when (instance? FileNotFoundException e) (second (re-find #"\(([^()]*)\)$" reason))) reason)]
    (ex-info (str "Cannot read the input " (if file (str "file " file) "of the command") ": " reason
                  ". Check the value of :in, then run the command again.")
             (if file {:input file} {}))))

(defn- open-input!
  "Opens a file before the command starts unless opening it may block."
  ^FileInputStream [in]
  ;; To open a named pipe is to wait for its writer, so only the copy does that.
  (when (and (instance? File in) (let [^File file in] (or (.isFile file) (.isDirectory file) (not (.exists file)))))
    (try (FileInputStream. ^File in)
         (catch IOException e (throw (unreadable in e))))))

(defn- noting-end
  "Passes on what is written. Sets ended? when the command takes no more of it."
  ^OutputStream [^OutputStream to ended?]
  (let [attempt! (fn [write!]
                   (try (write!)
                        ;; The command may have enough. The next read can block.
                        (.flush to)
                        (catch IOException e (reset! ended? true) (throw e))))]
    (proxy [OutputStream] []
      (write
        ([x] (attempt! #(if (number? x) (.write to (int x)) (.write to ^bytes x))))
        ([x offset length] (attempt! #(.write to ^bytes x (int offset) (int length))))))))

(defn- feed!
  "Copies the input to the command and closes it. Puts an error of the input into
  problem before the command can see the end of the input."
  [^Process process in in-enc problem]
  (try
    (with-open [to (.getOutputStream process)]
      (when in
        (let [ended? (atom false)
              out (noting-end to ended?)]
          (try (if (string? in)
                 (io/copy in out :encoding in-enc)
                 (io/copy in out :buffer-size 8192))
               ;; A command can end without reading all of its input.
               (catch Exception e (when-not @ended? (reset! problem e)))))))
    (catch IOException _)))

(defn- run [args]
  (let [[command options] (split-with string? args)
        {:keys [in in-enc out-enc dir env] :or {in-enc "UTF-8" out-enc "UTF-8" dir shell/*sh-dir* env shell/*sh-env*}} options
        _ (when *check!* (apply *check!* command))
        file (open-input! in)]
    (try
      (let [command (if (= 1 (count command)) ["sh" "-c" (first command)] (vec command))
            ^Process process (*start!* (builder command dir env))
            output (future (drain (.getInputStream process) out-enc))
            errors (future (drain (.getErrorStream process) "UTF-8"))
            problem (atom nil)]
        (Thread/startVirtualThread (bound-fn [] (feed! process (or file in) in-enc problem)))
        (let [result {:exit (.waitFor process) :out @output :err @errors}]
          (*go-on!*)
          (when-let [e @problem] (throw (unreadable in e)))
          result))
      (finally (when file (.close file))))))

(defn sh
  "Runs a program and returns :exit, :out and :err. One string is a shell
  command line; several strings are a program and its exact arguments.
  Options such as :dir and :in follow, as for clojure.java.shell/sh.
  Throws if the input cannot be read."
  [& args]
  (let [result (run args)]
    (*returned!* result args)
    result))

(def ^:private shown-limit 4000)

(defn sh!
  "Run sh and return its stdout only on success. A nonzero exit stops the
  cell, so earlier output from a failed command cannot become an answer."
  [& args]
  (let [{:keys [exit out err] :as result} (run args)]
    (when-not (zero? exit)
      (let [output (or (not-empty err) out)
            ;; What the message cannot have, the output of the cell has.
            print? (or (and (seq out) (seq err)) (> (count output) shown-limit))]
        (when print? (print out) (print err))
        (throw (ex-info (if (and print? (> (count output) shown-limit)) (str "Command exited " exit ".") (str "Command exited " exit ": " output))
                        {:exit exit :output (failure/cause result)}))))
    out))
