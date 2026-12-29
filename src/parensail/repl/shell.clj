(ns parensail.repl.shell
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell])
  (:import [java.io ByteArrayOutputStream InputStream]
           [java.nio.charset Charset]))

(def ^:dynamic *check!* nil)
(def ^:dynamic *start!*
  "Starts a process builder, so that a stop of the cell can end its commands."
  (fn [^ProcessBuilder builder] (.start builder)))

(def ^:dynamic *ran!*
  "Takes a command with the times of its start and end in milliseconds, because
  nobody knows which files a program writes."
  (constantly nil))

(def ^:dynamic *go-on!*
  "Throws if the cell was stopped. A command that the stop ended has an exit code
  like any other, and code after it must not take that for a result."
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

(defn sh
  "Runs a program and returns :exit, :out and :err. One string is a shell
  command line; several strings are a program and its exact arguments.
  Options such as :dir and :in follow, as for clojure.java.shell/sh."
  [& args]
  (let [[command options] (split-with string? args)
        {:keys [in in-enc out-enc dir env] :or {in-enc "UTF-8" out-enc "UTF-8" dir shell/*sh-dir* env shell/*sh-env*}} options]
    (when *check!* (apply *check!* command))
    (let [command (if (= 1 (count command)) ["sh" "-c" (first command)] (vec command))
          started (System/currentTimeMillis)
          ^Process process (*start!* (builder command dir env))
          output (future (drain (.getInputStream process) out-enc))
          errors (future (drain (.getErrorStream process) "UTF-8"))]
      ;; A command can end without reading all of its input.
      (future (try (with-open [to (.getOutputStream process)]
                     (when in (if (string? in) (io/copy in to :encoding in-enc) (io/copy in to))))
                   (catch java.io.IOException _)))
      (let [result {:exit (.waitFor process) :out @output :err @errors}]
        (*ran!* command started (System/currentTimeMillis))
        (*go-on!*)
        result))))

(def ^:private shown-limit 4000)

(defn- ending [text]
  (if (> (count text) shown-limit) (str "…" (subs text (- (count text) shown-limit))) text))

(defn sh!
  "Run sh and return its stdout only on success. A nonzero exit stops the
  cell, so earlier output from a failed command cannot become an answer."
  [& args]
  (let [{:keys [exit out err]} (apply sh args)]
    (when-not (zero? exit)
      (let [output (or (not-empty err) out)
            ;; What the message cannot have, the output of the cell has.
            print? (or (and (seq out) (seq err)) (> (count output) shown-limit))]
        (when print? (print out) (print err))
        (throw (ex-info (if (and print? (> (count output) shown-limit)) (str "Command exited " exit ".") (str "Command exited " exit ": " output))
                        {:exit exit :output (ending output)}))))
    out))
