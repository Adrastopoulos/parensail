(ns parensail.workspace.process-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.host :as repl]
            [parensail.workspace.output :as output]
            [parensail.workspace.process :as process])
  (:import [java.lang ProcessBuilder ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- running [text]
  (with-open [all (ProcessHandle/allProcesses)]
    (into [] (filter #(str/includes? (.orElse (.commandLine (.info ^ProcessHandle %)) "") text))
          (iterator-seq (.iterator all)))))

(defn- start-forking
  "A program whose children start more processes for some time, all with this text."
  ^Process [text]
  (.start (ProcessBuilder. ["sh" "-c" (str "for i in $(seq 40); do sh -c '" text " & wait' & done; wait")])))

(defn- left
  "How many of these processes do not end. A killed one can take a moment."
  [text]
  (loop [looks 200]
    (let [found (count (running text))]
      (if (or (zero? found) (zero? looks))
        found
        (do (Thread/sleep 50) (recur (dec looks)))))))

(defn- left-after
  "How many processes go on after end! ran while they were starting others."
  [end!]
  (reduce + (for [n (range 12)
                  :let [text (str "sleep " (+ 100000 (rand-int 900000)))
                        proc (start-forking text)]]
              (try
                (Thread/sleep (long (+ 5 (* 5 n))))
                (end! proc)
                (.destroyForcibly proc)
                (.waitFor proc)
                (left text)
                (finally (run! #(.destroyForcibly ^ProcessHandle %) (running text)))))))

(deftest nothing-that-a-repl-started-outlives-it
  (let [dir (.toFile (.toRealPath (Files/createTempDirectory "group" (make-array FileAttribute 0)) (make-array java.nio.file.LinkOption 0)))]
    (try
      (doseq [[what form] {"a command left it behind" "(sh \"%s > /dev/null 2>&1 &\")"
                           "the REPL ended itself" "(do (.start (Thread. (fn [] (sh \"trap '' TERM INT; %s\")))) (Thread/sleep 1000) (System/exit 3))"}
              :let [text (str "sleep " (+ 100000 (rand-int 900000)))
                    worker (repl/start (str dir) {:operations {}})]]
        (try
          (let [cell (future (try (repl/evaluate worker "agent" (format form text) (output/open)) (catch clojure.lang.ExceptionInfo _)))]
            (is (loop [looks 200] (or (seq (running text)) (when (pos? looks) (Thread/sleep 20) (recur (dec looks))))) what)
            @cell)
          (.close worker)
          (is (zero? (left text)) what)
          (finally (.close worker) (run! #(.destroyForcibly ^ProcessHandle %) (running text)))))
      (finally (.delete dir)))))

(deftest a-stop-ends-processes-that-are-just-starting
  (is (zero? (left-after process/terminate!))))
