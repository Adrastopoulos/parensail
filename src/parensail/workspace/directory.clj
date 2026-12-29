(ns parensail.workspace.directory
  "Launching the client does not grant access to the launch directory."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io IOException]
           [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn resolve-path
  "The file that a person named, relative to the directory where they are."
  ^java.io.File [base path]
  (let [home (System/getProperty "user.home")]
    (cond
      (= path "~") (io/file home)
      (str/starts-with? path "~/") (io/file (str home (subs path 1)))
      (.isAbsolute (io/file path)) (io/file path)
      :else (io/file base path))))

(defn- scratch! []
  (let [xdg (System/getenv "XDG_DATA_HOME")
        data (if (and xdg (.isAbsolute (io/file xdg))) (io/file xdg)
                 (io/file (System/getProperty "user.home") ".local" "share"))
        folder (.toPath (io/file data "parensail" "scratch"))
        attrs (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rwx------"))])]
    (Files/createDirectories folder attrs)
    (when-not (Files/isDirectory folder (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (throw (ex-info "Scratch must be a private directory, not a link." {})))
    (sandbox/workspace (.toFile folder))))

(defn start [cwd path]
  (if (and (nil? path) (sandbox/contains-home? cwd))
    {:workspace (scratch!) :scratch-origin cwd}
    {:workspace (sandbox/workspace (resolve-path cwd (or path ".")))}))

(defn drop-grants [settings]
  ;; An exact host command or relative --read approved in one directory may
  ;; mean something else in another. Only the trusted global tools carry over.
  (-> settings
      (dissoc :read-paths :allowed-commands :allow-search)
      (assoc :executables (:configured-executables settings))))

(defn change [{:keys [workspace scratch-origin] :as settings} path]
  (let [next (sandbox/workspace (resolve-path (or scratch-origin workspace) path))]
    (when-not (= next workspace)
      (-> (drop-grants settings)
          (dissoc :resume :scratch-origin :guidance)
          (assoc :workspace next :switched? true)))))

(defn directories [base prefix]
  ;; Only the local picker sees these names. Do not recursively index home.
  (try
    (with-open [stream (Files/newDirectoryStream (.toPath (resolve-path base prefix)))]
      (->> (iterator-seq (.iterator stream))
           (take 2048)
           (filter #(.isDirectory (.toFile ^Path %)))
           (map #(str (.getFileName ^Path %)))
           sort vec))
    (catch IOException _ [])))
