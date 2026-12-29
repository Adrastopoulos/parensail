(ns parensail.workspace.home
  "The parts of the user's home that sandboxed commands may read. Each command
  has an empty home of its own, with links to these. A tool that keeps writable
  files beside its cache works when only the parts of the cache are named."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn locate
  "Takes the paths of :home-paths in the user's configuration. Returns
  [relative canonical] for each that exists."
  [paths]
  (when-not (or (nil? paths) (sequential? paths))
    (throw (ex-info "Expected a vector of paths for :home-paths." {})))
  (vec (for [path paths
             :let [relative (when (and (string? path) (str/starts-with? path "~/")) (subs path 2))
                   _ (when (or (nil? relative) (some #{"" "." ".."} (str/split relative #"/" -1)))
                       (throw (ex-info (str "Expected a path below your home, such as \"~/.cache/tool\", in :home-paths: "
                                            (pr-str path)) {})))
                   file (io/file (System/getProperty "user.home") relative)]
             :when (.exists file)]
         [relative (.getCanonicalPath file)])))

(defn link!
  "Fills the empty home of a command before anything runs in it."
  [located scratch]
  (doseq [[relative target] located
          :let [^File link (io/file scratch relative)]]
    (io/make-parents link)
    (Files/createSymbolicLink (.toPath link) (.toPath (io/file target)) (make-array FileAttribute 0))))
