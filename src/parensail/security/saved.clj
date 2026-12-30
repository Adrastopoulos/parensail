(ns parensail.security.saved
  "The permission rules that a person saved for one project. They are stored beside the
  saved sessions, where neither the sandbox nor the live image can write."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [parensail.security.permissions :as permissions]
            [parensail.session.history :as history])
  (:import [java.io File IOException]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption]))

(def ^:private changing "Held while one change reads and writes the file." (Object.))

(defn- file ^File [settings] (io/file (history/shared-directory settings) "rules.edn"))

(defn- read-all [settings]
  (let [path (.toPath (file settings))]
    (if (Files/isRegularFile path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (let [saved (try (edn/read-string (Files/readString path))
                       (catch Exception e (throw (ex-info (str "Cannot read " path ". Correct or remove it.") {} e))))]
        (when-not (and (map? saved) (every? map? (vals saved)))
          (throw (ex-info (str "Invalid permission rules in " path ". Correct or remove it.") {})))
        saved)
      {})))

(defn load-for
  "The rules of a project, by :allow, :ask and :deny."
  [settings project]
  (when-not (:no-history settings) (get (read-all settings) project)))

(defn change!
  "Saves rules of a project under :allow, :ask or :deny, or removes them with a nil kind.
  Returns all rules of the project."
  [settings project kind rules]
  (when (:no-history settings) (throw (ex-info "This session does not persist data." {})))
  (locking changing
    (let [saved (read-all settings)
          changed (reduce #(permissions/change-rules %1 kind %2) (get saved project) rules)]
      (try
        (history/write-private! (history/shared-directory! settings) "rules.edn"
                                (.getBytes (pr-str (if (seq changed) (assoc saved project changed) (dissoc saved project))) StandardCharsets/UTF_8))
        changed
        (catch IOException e (throw (ex-info "Cannot save the permission rules." {} e)))))))
