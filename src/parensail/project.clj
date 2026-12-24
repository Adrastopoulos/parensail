(ns parensail.project
  "All inspections, including Git configured by the repo, run in a separate
  read-only project sandbox without any extra grants from the session."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.host :as host]
            [parensail.search :as search]))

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

(defn- no-repository? [{:keys [exit out]}]
  ;; A Git permission or index error is not permission to list ignored files.
  (and (= 128 exit) (str/starts-with? out "fatal: not a git repository (or any of the parent directories)")))

(defn candidates [workspace]
  (let [result (files workspace ["--cached" "--others"] ["."])]
    (if (no-repository? result)
      (let [paths (listing (host/project {:workspace workspace :read-only? true :read-stdout read-paths}
                                         "/usr/bin/find" "-P" "." "-type" "d" "(" "-name" ".?*" "-o"
                                         "-name" "node_modules" "-o" "-name" "target" "-o" "-name" "build"
                                         "-o" "-name" "dist" ")" "-prune" "-o" "-type" "f" "-print0"))]
        (mapv #(subs % 2) paths))
      (listing result))))

(defn search
  "Literal search. The reported column is a one-based byte position, not a character index."
  ([workspace text] (search workspace text "."))
  ([workspace text path]
   (when-not (and (string? text) (<= 1 (count text) 4096) (not (re-find #"[\u0000\r\n]" text)))
     (throw (ex-info "Search for one literal line of text, up to 4096 characters." {})))
   (when-not (and (string? path) (not (str/blank? path)) (<= (count path) 4096)
                  (not (str/starts-with? path "/")) (not (str/includes? path "\u0000"))
                  (not-any? #{".." ".git"} (str/split (str/lower-case path) #"/")))
     (throw (ex-info "Search inside the workspace with a relative path." {})))
   (let [run #(git workspace ["grep" % "--exclude-standard" "--no-textconv" "--no-ext-grep"
                              "--no-color" "--no-heading" "--no-break" "--column" "-I" "-H" "-n" "-z" "-F"
                              "-e" text "--" path] (fn [in] (search/read-matches in text)))
         result (run "--untracked")
         {:keys [exit stdout out]} (if (no-repository? result) (run "--no-index") result)]
     (when-not (and (#{0 1} exit) stdout (str/blank? out))
       (throw (ex-info (or (not-empty (str/trim out)) "Search did not finish.") {})))
     stdout)))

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
