(ns parensail.image.store
  "Live definitions that a person chose to keep. They are data beside the saved
  sessions, and the core sends them to each new image. It never runs them itself."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [parensail.session.history :as history])
  (:import [java.io IOException]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private limit 1048576)
(def ^:private attributes
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))]))

(defn- read-profile [^Path path]
  (when (Files/exists path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
    (when-not (Files/isRegularFile path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (throw (ex-info "The live profile is not a regular file." {})))
    (with-open [in (Files/newInputStream path (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
      (let [bytes (.readNBytes in (inc limit))]
        (when (> (alength bytes) limit) (throw (ex-info "Live profile exceeds 1 MiB." {})))
        (let [data (try (json/read-str (String. bytes StandardCharsets/UTF_8) :key-fn keyword
                                       :extra-data-fn json/on-extra-throw)
                        ;; data.json signals malformed tokens with java.lang.Exception.
                        (catch Exception e (throw (ex-info "Cannot decode the private live profile." {} e))))]
          (when-not (and (map? data) (string? (:revision data)) (vector? (:entries data))
                         (or (nil? (:previous data)) (vector? (:previous data))))
            (throw (ex-info "Invalid live profile." {})))
          data)))))

(defn load-profile [settings]
  (when-not (:no-history settings)
    (try (read-profile (.toPath (io/file (history/shared-directory settings) "live.json")))
         (catch IOException e (throw (ex-info "Cannot read the private live profile." {} e))))))

(defn- replace! [^Path dir path data]
  (let [bytes (.getBytes (json/write-str data :escape-unicode false) StandardCharsets/UTF_8)]
    (when (> (alength bytes) limit) (throw (ex-info "Live profile exceeds 1 MiB." {})))
    (let [temp (Files/createTempFile dir ".live-" ".json" attributes)]
      (try (Files/write temp bytes (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
           (Files/move temp path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
           (finally (Files/deleteIfExists temp))))))

(defn save! [settings revision entries previous]
  (when (:no-history settings) (throw (ex-info "This session does not persist data." {})))
  (try
    (let [dir (.toPath ^java.io.File (history/shared-directory! settings))
          path (.resolve dir "live.json")
          data {:revision (str (random-uuid)) :entries entries :previous previous}]
      ;; Serialize the short compare-and-replace only. No worker runs or
      ;; approval dialogs while holding the interprocess lock.
      (locking attributes
        (with-open [channel (FileChannel/open (.resolve dir "live.lock")
                                              #{StandardOpenOption/CREATE StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS}
                                              attributes)]
          ;; Closing the channel releases the lock.
          (when-not (.tryLock channel)
            (throw (ex-info "Another session is saving changes. Try again after it finishes." {})))
          (when-not (= revision (:revision (read-profile path)))
            (throw (ex-info "Another session changed the saved image. Reopen it before saving." {})))
          (replace! dir path data)
          data)))
    (catch IOException e (throw (ex-info "Cannot save the private live profile." {} e)))))
