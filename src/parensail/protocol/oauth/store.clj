(ns parensail.protocol.oauth.store
  "Sign-ins to servers, in one private file for each address, beside the saved
  sessions. Neither the sandbox nor the live image can read them."
  (:refer-clojure :exclude [load])
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [parensail.session.history :as history]
            [parensail.security.secrets :as secrets])
  (:import [java.io File IOException]
           [java.nio.channels FileChannel]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util UUID]
           [java.util.concurrent ConcurrentHashMap TimeUnit]
           [java.util.concurrent.locks ReentrantLock]
           [java.util.function Function]))

(defonce ^:private unsaved (atom {}))
(defonce ^:private ^ConcurrentHashMap locks (ConcurrentHashMap.))

(defn- private-to-user [mode]
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString mode))]))

(def ^:private private-file (private-to-user "rw-------"))

(defn- directory ^File [settings]
  (let [dir (io/file (history/shared-directory settings) "credentials")]
    (when (Files/isSymbolicLink (.toPath dir))
      (throw (ex-info "The sign-in directory cannot be a symbolic link." {})))
    dir))

(defn- directory! ^File [settings]
  (let [dir (directory settings)
        path (.toPath dir)]
    ;; Files in the workspace are open to the sandbox.
    (history/check-storage! settings)
    (history/shared-directory! settings)
    (Files/createDirectories path (private-to-user "rwx------"))
    (Files/setPosixFilePermissions path (PosixFilePermissions/fromString "rwx------"))
    dir))

(defn- file-name [^String url extension]
  (str (UUID/nameUUIDFromBytes (.getBytes url "UTF-8")) extension))

(defn load
  "The sign-in for exactly this server address, or nil."
  [settings url]
  (let [saved (if (:no-history settings)
                (get @unsaved url)
                (let [path (.toPath (io/file (directory settings) (file-name url ".edn")))]
                  (when (Files/isRegularFile path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                    (history/check-storage! settings)
                    (let [saved (try (edn/read-string (Files/readString path)) (catch Exception _ nil))]
                      (when-not (and (map? saved) (= url (:url saved)))
                        (throw (ex-info (str "Cannot read the sign-in in " path ". Remove the file and sign in again.") {})))
                      saved))))]
    (secrets/note! (:access-token saved) (:refresh-token saved) (:client-secret saved))
    saved))

(defn- write! [settings url saved]
  (let [dir (.toPath (directory! settings))
        temp (Files/createTempFile dir ".sign-in-" ".edn" private-file)]
    (try
      (Files/writeString temp (pr-str saved) (into-array OpenOption [StandardOpenOption/WRITE StandardOpenOption/SYNC]))
      (Files/move temp (.resolve dir ^String (file-name url ".edn"))
                  (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
      (finally (Files/deleteIfExists temp)))))

(defn save! [settings url sign-in]
  (let [saved (into {:url url} (filter (comp some? val)) (dissoc sign-in :url))]
    (secrets/note! (:access-token saved) (:refresh-token saved) (:client-secret saved))
    (if (:no-history settings)
      (swap! unsaved assoc url saved)
      (try (write! settings url saved)
           (catch IOException _ (throw (ex-info "Cannot save the sign-in." {})))))
    saved))

(defn forget! [settings url]
  (if (:no-history settings)
    (swap! unsaved dissoc url)
    (Files/deleteIfExists (.toPath (io/file (directory settings) (file-name url ".edn")))))
  nil)

(def ^:private lock-limit-ms
  "How long to wait for others that change a sign-in. They make a few requests, each
  of at most 20 seconds. Only one that hangs or is suspended takes longer."
  60000)

(defn- busy [url]
  (ex-info (str "Another Parensail process has been changing the sign-in for " url " for " (quot lock-limit-ms 1000)
                " seconds. It can be suspended. Go on with it or end it, and try again.")
           {:temporary true}))

(defn- lock-file! [^FileChannel channel url]
  (let [end (+ (System/nanoTime) (* 1000000 (long lock-limit-ms)))]
    (loop []
      (when-not (.tryLock channel)
        (when-not (neg? (- (System/nanoTime) end)) (throw (busy url)))
        (Thread/sleep 50)
        (recur)))))

(defn exclusively
  "Runs f while no other thread or Parensail process changes the sign-in for url.
  Throws if that takes too long."
  [settings url f]
  (let [^ReentrantLock lock (.computeIfAbsent locks url (reify Function (apply [_ _] (ReentrantLock.))))]
    ;; A file lock belongs to the whole process, so threads need their own.
    (when-not (.tryLock lock (long lock-limit-ms) TimeUnit/MILLISECONDS) (throw (busy url)))
    (try
      (if (:no-history settings)
        (f)
        (let [^Path path (.toPath (io/file (directory! settings) (file-name url ".lock")))]
          (with-open [channel (FileChannel/open path #{StandardOpenOption/CREATE StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS}
                                                private-file)]
            (lock-file! channel url)
            (f))))
      (finally (.unlock lock)))))
