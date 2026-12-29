(ns parensail.security.grants
  "Approvals that a person keeps for one project. They are stored beside the
  saved sessions, where neither the sandbox nor the live image can write."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [parensail.session.history :as history])
  (:import [java.io File IOException]
           [java.nio.file CopyOption Files LinkOption OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private private-file
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))]))

(defn- file ^File [settings] (io/file (history/shared-directory settings) "grants.edn"))

(defn- read-all [settings]
  (let [path (.toPath (file settings))]
    (if (Files/isRegularFile path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (let [saved (try (edn/read-string (Files/readString path))
                       (catch Exception e (throw (ex-info (str "Cannot read " path ". Correct or remove it.") {} e))))]
        (when-not (and (map? saved) (every? #(and (set? %) (every? map? %)) (vals saved)))
          (throw (ex-info (str "Invalid approvals in " path ". Correct or remove it.") {})))
        saved)
      {})))

(defn load-for
  "The kept grants of a project."
  [settings project]
  (when-not (:no-history settings) (get (read-all settings) project)))

(defn save!
  "Replaces the kept grants of a project. An empty set forgets them."
  [settings project grants]
  (when (:no-history settings) (throw (ex-info "This session does not persist data." {})))
  (locking private-file
    (let [dir (.toPath ^File (history/shared-directory! settings))
          saved (read-all settings)
          temp (Files/createTempFile dir ".grants-" ".edn" private-file)]
      (try
        (Files/writeString temp (pr-str (if (seq grants) (assoc saved project (set grants)) (dissoc saved project)))
                           (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
        (Files/move temp (.toPath (file settings))
                    (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
        (catch IOException e (throw (ex-info "Cannot save the approvals." {} e)))
        (finally (Files/deleteIfExists temp))))))
