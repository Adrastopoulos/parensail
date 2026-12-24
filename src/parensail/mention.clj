(ns parensail.mention
  (:require [clojure.string :as str])
  (:import [java.util.regex Pattern]))

(defn active
  "Active trailing file reference, with the UTF-16 offset of @. Quote paths
  containing spaces; a closing quote or unquoted whitespace ends completion."
  [line]
  (when (and (str/includes? line "@") (not (str/starts-with? (str/triml line) "/")))
    (let [m (re-matcher #"(?:^|\s)(@)(?:\"((?:[^\"\\\r\n]|\\[\"\\])*+)|([^\s@\"\\]*))\z" line)]
      (when (.find m)
        {:start (.start m 1)
         :query (or (.group m 3) (str/replace (.group m 2) #"\\([\"\\])" "$1"))}))))

(defn- reference [path]
  [(str "@" (if (re-find #"[\s@\"\\]" path) (pr-str path) path)) nil])

(defn- ranked-files [^String query paths]
  ;; Preserve catalog order within ranks, retaining at most one menu per rank.
  (let [flags (bit-or Pattern/LITERAL Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE)
        matcher (re-matcher (Pattern/compile query flags) "")
        ranks (vec (repeatedly 4 #(java.util.ArrayList.)))
        n (count query)]
    (doseq [^String path paths
            :when (.find (.reset matcher path))]
      (let [rank (cond
                   (= n (count path)) 0
                   (and (= n (- (count path) (inc (.lastIndexOf path "/"))))
                        (.regionMatches path true (- (count path) n) query 0 n)) 1
                   (zero? (.start matcher)) 2
                   :else 3)
            ^java.util.ArrayList bucket (nth ranks rank)]
        (when (< (.size bucket) 100) (.add bucket path))))
    (mapcat identity ranks)))

(defn options [query paths]
  (into [] (comp (take 100) (map reference))
        (if (empty? query) paths (ranked-files query paths))))
