(ns parensail.security.secrets
  "Keep credentials only for the request that used them, including a retry or
  refresh on another thread. Never turn old tokens into permanent process state."
  (:require [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [java.net URLEncoder]
           [java.nio.charset StandardCharsets]))

(def ^:dynamic *known* nil)

(defn note!
  "Hides even short credentials, including their form-encoded spelling."
  [& values]
  (when *known*
    (swap! *known* into (comp (filter #(and (string? %) (not (str/blank? %))))
                              (mapcat (fn [^String value] [value (URLEncoder/encode value StandardCharsets/UTF_8)])))
           values))
  nil)

(defn redact
  "Removes the known credentials and more from every string and keyword in data."
  ([data] (redact data nil))
  ([data more]
   (let [values (sort-by (comp - count) (into (if *known* @*known* #{}) more))
         hide (fn [text] (reduce #(str/replace %1 %2 "[redacted]") text values))]
     (if (empty? values)
       data
       (walk/postwalk (fn [x]
                        (cond (string? x) (hide x)
                              (keyword? x) (let [text (subs (str x) 1), hidden (hide text)] (if (= text hidden) x hidden))
                              :else x))
                      data)))))
