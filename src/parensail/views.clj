(ns parensail.views
  "Presentation functions that run locally by default, or in a live image
  when redefined. Inputs are data, never sessions, handles or callbacks."
  (:require [clojure.string :as str]))

(defn- counted [n noun]
  (str n " " noun (when-not (= 1 n) "s")))

(defn changes-heading
  "Heading for /changes. Counts describe only retained entries."
  [items omitted]
  (let [shown (count items)
        exits (keep :exit items)]
    (str (if omitted (str "Last " shown "/" (+ shown omitted)) "Changes")
         " · " (counted (count (into #{} (keep :path) items)) "file")
         " · " (counted (count exits) "command")
         " · " (count (remove zero? exits)) " nonzero")))

(defn change-list
  "The retained /changes rows. A file event has path, line, added, removed;
  a command event has command and exit."
  [items]
  (str/join "\n" (for [{:keys [path line added removed command exit]} items]
                   (if path
                     (str path ":" line "  +" added " −" removed)
                     (str "exit " exit "  " command)))))

(defn token-summary
  "Token usage for /context. Unreported fields are absent, not zero."
  [counts]
  (str/join " · " (for [[key label] [[:input "input"] [:output "output"]
                                     [:cache-read "cache read"] [:cache-write "cache write"]]
                        :let [n (counts key)] :when n]
                    (str n " " label))))

(defn turn-summary
  "Compact completion line: elapsed time, cells, distinct files and line counts."
  [{:keys [elapsed cells files added removed]}]
  (str elapsed " · " (counted cells "cell")
       (when (pos? files) (str " · " (counted files "file") " · +" added " −" removed))))
