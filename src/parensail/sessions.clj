(ns parensail.sessions
  (:require [clojure.string :as str])
  (:import [java.time Instant ZoneId]
           [java.time.format DateTimeFormatter]
           [java.util Locale]))

(def ^:private date-format
  (.withZone (DateTimeFormatter/ofPattern "MMM d HH:mm") (ZoneId/systemDefault)))

(defn describe [{:keys [title updated-at interrupted?]}]
  (str (.format date-format (Instant/ofEpochMilli updated-at))
       "  " (when interrupted? "[interrupted] ") title))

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
    (str/join "\n" (for [item items] (str (subs (:id item) 0 8) "  " (describe item))))
    "No saved sessions in this workspace."))
