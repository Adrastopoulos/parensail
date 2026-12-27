(ns parensail.repl.shell
  (:require [clojure.java.shell :as shell]))

(def ^:dynamic *check!* nil)

(defn sh
  "Runs a program and returns :exit, :out and :err. One string is a shell
  command line; several strings are a program and its exact arguments.
  Options such as :dir and :in follow, as for clojure.java.shell/sh."
  [& args]
  (let [[command options] (split-with string? args)]
    (when *check!* (apply *check!* command))
    (apply shell/sh (concat (if (= 1 (count command)) ["sh" "-c" (first command)] command) options))))
