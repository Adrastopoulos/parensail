(ns parensail.workspace.scratch
  "Where the temporary directories of this process are. A system deletes what
  nobody read for some days from its own temporary directory, also while a chat
  waits. It would not do that here, so this finds what a killed process left."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.once :refer [once]])
  (:import [java.io File IOException]
           [java.nio.channels FileChannel OverlappingFileLockException]
           [java.nio.file Files LinkOption OpenOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private ^"[Ljava.nio.file.attribute.FileAttribute;" private-directory
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rwx------"))]))

(defn- root ^File []
  (let [xdg (System/getenv "XDG_CACHE_HOME")
        cache (if (and xdg (.isAbsolute (io/file xdg))) (io/file xdg) (io/file (System/getProperty "user.home") ".cache"))
        dir (.toPath (io/file cache "parensail" "tmp"))]
    (Files/createDirectories dir private-directory)
    (.toFile (.toRealPath dir (make-array LinkOption 0)))))

(defn- open-lock ^FileChannel [^File file & options]
  (FileChannel/open (.toPath file) (into-array OpenOption (cons StandardOpenOption/WRITE options))))

(defn- claim!
  "Creates a directory with a lock beside it that lives as long as this process."
  [root]
  (loop []
    (let [name (str (random-uuid))
          file (io/file root (str name ".lock"))
          channel (open-lock file StandardOpenOption/CREATE_NEW)
          lock (.lock channel)]
      ;; Another process can delete the file before it is locked.
      (if (.exists file)
        {:root root :lock lock :dir (Files/createDirectory (.toPath (io/file root name)) private-directory)}
        (do (.close channel) (recur))))))

(defonce ^:private own (once #(claim! (root))))

(defn create!
  "A new directory that only this user can read."
  ^String []
  (str (Files/createTempDirectory (:dir @own) "" private-directory)))

(defn- delete-abandoned! [remove! ^File file]
  (try
    (with-open [channel (open-lock file)]
      (when (.tryLock channel)
        (let [dir (str/replace (str file) #"\.lock$" "")]
          (when (or (not (.exists (io/file dir))) (remove! dir)) (.delete file)))))
    (catch OverlappingFileLockException _ nil)
    (catch IOException _ nil)))

(defn sweep!
  "Deletes the directories of processes that ended without doing it."
  [remove!]
  (let [{:keys [^File root dir]} @own]
    (doseq [^File file (.listFiles root)
            ;; When a process closes any descriptor of a file, it loses its lock on it.
            :when (and (str/ends-with? (.getName file) ".lock") (not= (str file) (str dir ".lock")))]
      (delete-abandoned! remove! file))))

(defn release!
  "Deletes the empty directory of this process and its lock."
  []
  (when (realized? own)
    (let [{:keys [dir]} @own]
      (when (.delete (io/file (str dir))) (.delete (io/file (str dir ".lock")))))))
