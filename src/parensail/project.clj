(ns parensail.project
  "Local inspection for the editor, not a grant to the model. All subprocesses
  run in the read-only project sandbox, including Git configured by the repo."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.host :as host]))

(defn- git
  ([workspace args] (git workspace args nil))
  ([workspace args read-stdout]
   (apply host/project {:workspace workspace :read-only? true :read-stdout read-stdout}
          "git" "--no-pager" "--literal-pathspecs" "-c" "core.fsmonitor=false" args)))

(defn- read-paths [stream]
  ;; Split on NUL, not whitespace. Keep only complete records, even at a
  ;; buffer boundary. A repository controls the size of its own index.
  (let [reader (io/reader stream :encoding "UTF-8")
        buf (char-array 8192)
        tail (StringBuilder.)]
    (loop [paths (transient [])]
      (let [n (.read reader buf)]
        (cond
          (or (> (count paths) 100000) (> (.length tail) 8192))
          (do (.transferTo reader (java.io.Writer/nullWriter)) ::too-large)
          (neg? n) (persistent! paths)
          :else
          (let [chunk (.append tail buf 0 n)]
            (recur (loop [from 0, acc paths]
                     (let [end (.indexOf chunk "\u0000" (int from))]
                       (if (neg? end)
                         (do (.delete chunk 0 (int from)) acc)
                         (recur (inc end) (conj! acc (.substring chunk (int from) end)))))))))))))

(defn- listing [{:keys [exit stdout]}]
  (when (zero? exit)
    (when (= stdout ::too-large)
      (throw (ex-info "File list exceeds 100,000 entries or contains a path over 8 KiB." {})))
    stdout))

(defn- files [workspace flags paths]
  (git workspace (concat ["ls-files" "-z" "--exclude-standard"] flags ["--"] paths) read-paths))

(defn candidates [workspace]
  (let [{:keys [exit out] :as result} (files workspace ["--cached" "--others"] ["."])]
    ;; Only fall back for a non-repository. A Git permission or index error
    ;; is not permission to start listing the repository's ignored files.
    (if (and (= 128 exit) (str/starts-with? out "fatal: not a git repository (or any of the parent directories)"))
      (let [paths (listing (host/project {:workspace workspace :read-only? true :read-stdout read-paths}
                                         "/usr/bin/find" "-P" "." "-type" "d" "(" "-name" ".?*" "-o"
                                         "-name" "node_modules" "-o" "-name" "target" "-o" "-name" "build"
                                         "-o" "-name" "dist" ")" "-prune" "-o" "-type" "f" "-print0"))]
        (mapv #(subs % 2) paths))
      (listing result))))

(defn diff [workspace path]
  (let [paths (if path [path] [])
        untracked (listing (files workspace ["--others"] paths))
        head? (zero? (:exit (git workspace ["rev-parse" "--quiet" "--verify" "HEAD"])))
        patch (fn [options]
                (let [args (concat ["diff" "--no-ext-diff" "--no-textconv" "--no-color"] options ["--"] paths)
                      {:keys [out exit]} (git workspace args)]
                  (when-not (zero? exit) (throw (ex-info (str/trim out) {})))
                  (str/trim-newline out)))]
    (when-not untracked
      (throw (ex-info "No Git worktree or invalid project path." {})))
    (cond
      (and path (= [path] untracked))
      (let [{:keys [out exit]} (git workspace ["diff" "--no-index" "--no-ext-diff" "--no-textconv"
                                               "--no-color" "--" "/dev/null" path])]
        (when-not (#{0 1} exit) (throw (ex-info (str/trim out) {})))
        {:patch out :untracked (when (str/blank? out) untracked)})

      :else
      {:untracked untracked
       :patch (if head? (patch ["HEAD"])
                  (str/join "\n" (remove str/blank? [(patch ["--cached"]) (patch [])])))})))
