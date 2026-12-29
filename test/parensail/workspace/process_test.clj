(ns parensail.workspace.process-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.workspace.process :as process])
  (:import [java.lang ProcessBuilder ProcessHandle]))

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

(deftest a-stop-ends-processes-that-are-just-starting
  (is (zero? (left-after process/terminate!))))
