(ns parensail.workspace.command-line
  "Commands as a person types and reads them. It holds no permission and has no effect."
  (:require [clojure.string :as str]))

(defn parse
  "The argument vector for a shell line. A line without shell syntax needs no
  shell, so that a person can allow its program and subcommand for later."
  [line]
  (if (re-matches #"[\w@%+:,./-]+( [\w@%+=:,./-]+)*" line)
    (str/split line #" ")
    ["/bin/sh" "-c" line]))

(defn text
  "The line for an argument vector."
  [[program flag line & more :as argv]]
  (if (and (= ["/bin/sh" "-c"] [program flag]) line (not more))
    line
    (str/join " " (map #(if (re-matches #"[\w@%+=:,./-]+" %) % (pr-str %)) argv))))
