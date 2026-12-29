(ns parensail.session.sessions
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.ui.ribbon :as ribbon])
  (:import [java.time Instant ZoneId]
           [java.time.format DateTimeFormatter]
           [java.util Locale]))

(def ^:private ^DateTimeFormatter date-format
  (.withZone (DateTimeFormatter/ofPattern "MMM d HH:mm") (ZoneId/systemDefault)))

(defn- directory [{:keys [workspace] :as item}]
  ;; Only items from all workspaces have the key. Older saves don't name theirs.
  (when (contains? item :workspace)
    (if workspace (ribbon/path workspace) "unknown directory")))

(defn- details [{:keys [title updated-at interrupted?]} directory]
  (str (.format date-format (Instant/ofEpochMilli updated-at)) "  "
       (when directory (str directory "  "))
       (when interrupted? "[interrupted] ") title))

(defn describe
  "One menu row. It has only the name of the directory, to leave room for the title."
  [item]
  (let [path (directory item)]
    (details item (when path (or (not-empty (.getName (io/file path))) path)))))

(defn labels
  "Returns the short ID of each item, or the full ID where items share a short one."
  [items]
  (let [short-id #(subs (:id %) 0 8)
        uses (frequencies (map short-id items))]
    (map #(if (= 1 (uses (short-id %))) (short-id %) (:id %)) items)))

(defn matching
  "An ID prefix wins over a coincidental title. Never choose between matches."
  [items query]
  (let [part (.toLowerCase (str/trim query) Locale/ROOT)]
    (cond
      (empty? part) items
      (re-matches #"[0-9a-f]{8}(?:-[0-9a-f]{0,4}){0,3}(?:-[0-9a-f]{0,12})?" part)
      (filter #(str/starts-with? (:id %) part) items)
      :else
      (or (when (re-matches #"[0-9a-f]{1,7}" part)
            (seq (filter #(str/starts-with? (:id %) part) items)))
          (filter #(str/includes? (.toLowerCase ^String (:title %) Locale/ROOT) part) items)))))

(defn listing [items]
  (if (seq items)
    (str/join "\n" (map #(str %1 "  " (details %2 (directory %2))) (labels items) items))
    "No saved sessions."))
