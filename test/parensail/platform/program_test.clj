(ns parensail.platform.program-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.platform.program :as program])
  (:import [java.io File]))

(deftest a-program-that-asks-gets-an-empty-answer-and-one-that-hangs-is-ended
  (is (= {:exit 1 :out "no answer\n"}
         (program/ask! {:seconds 20} "/bin/sh" "-c" "read -r answer || { echo 'no answer'; exit 1; }")))
  (is (= "why\n" (:out (program/ask! {:seconds 20 :errors? true} "/bin/sh" "-c" "echo why >&2"))))
  (is (= 300000 (count (:out (program/ask! {:seconds 20} "/bin/sh" "-c" "head -c 300000 /dev/zero")))) "more than a pipe holds")
  (is (nil? (program/ask! {:seconds 1} "/bin/sh" "-c" "exec sleep 60"))))

(defn- foreign-starts
  "The places in a source text that start something other than a thread or a server,
  or take one of the other ways of Java and Clojure to a program."
  [text]
  (concat
   (re-seq #"\(\.exec |ProcessBuilder/startPipeline|clojure\.java\.process|\(shell/sh \"" text)
   ;; Matchers of regular expressions have a .start too.
   (remove #(re-find #"^\(\.start (?:thread|server|m|matcher|found)[ )]" %) (re-seq #"\(\.start [^ )]*." text))
   ;; The last step of (doto (Thread. ...) .start).
   (let [found (re-matcher #"\s\.start\)" text)]
     (loop [others []]
       (if (.find found)
         (let [before (subs text (max 0 (- (.start found) 600)) (.start found))
               made (last (re-seq #"\((?:Thread\.|HttpServer/create|ProcessBuilder\.)|-command |host/command" before))]
           (recur (cond-> others (not (#{"(Thread." "(HttpServer/create"} made)) (conj (str made " … .start")))))
         others)))))

(deftest nothing-else-in-the-source-starts-a-program
  (is (= ["(.start builder)"] (foreign-starts "(let [proc (.start builder)])")))
  (is (seq (foreign-starts "(-> (ProcessBuilder. command) .start)")))
  (is (empty? (foreign-starts "(doto (Thread. f) (.setDaemon true) .start) (.start thread)")))
  (let [sources (filter (fn [^File file] (and (str/ends-with? (.getName file) ".clj") (not= "program.clj" (.getName file))))
                        (file-seq (io/file "src")))]
    (is (< 100 (count sources)))
    (is (empty? (for [file sources, start (foreign-starts (slurp file))] [(str file) start])))))
