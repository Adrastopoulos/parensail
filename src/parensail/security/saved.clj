(ns parensail.security.saved
  "The permission rules that a person saved for one project. They are stored beside the
  saved sessions, where neither the sandbox nor the live image can write."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [parensail.security.permissions :as permissions]
            [parensail.session.history :as history])
  (:import [java.io File IOException]
           [java.nio.file CopyOption Files LinkOption OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private private-file
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))]))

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
  (locking private-file
    (let [dir (.toPath ^File (history/shared-directory! settings))
          saved (read-all settings)
          changed (reduce #(permissions/change-rules %1 kind %2) (get saved project) rules)
          temp (Files/createTempFile dir ".rules-" ".edn" private-file)]
      (try
        (Files/writeString temp (pr-str (if (seq changed) (assoc saved project changed) (dissoc saved project)))
                           (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
        (Files/move temp (.toPath (file settings))
                    (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
        changed
        (catch IOException e (throw (ex-info "Cannot save the permission rules." {} e)))
        (finally (Files/deleteIfExists temp))))))
