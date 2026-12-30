(ns parensail.workspace.project
  "All inspections, including Git configured by the repo, run in a separate
  read-only project sandbox without any extra grants from the session."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.workspace.host :as host]
            [parensail.workspace.search :as search]))

(defn- git
  ([workspace args] (git workspace args nil))
  ([workspace args read-stdout]
   (apply host/inspect {:workspace workspace :read-stdout read-stdout}
          "git" "--no-pager" "--literal-pathspecs" "-c" "core.fsmonitor=false" args)))

(defn revision [workspace]
  ;; An explicit runtime query needs just HEAD. Don't run filters, walk the
  ;; worktree or treat a remote-tracking ref as the state of a server.
  (let [{:keys [exit out]} (git workspace ["rev-parse" "--verify" "HEAD"])]
    (when (zero? exit) (re-matches #"(?:[0-9a-f]{40}|[0-9a-f]{64})" (str/trim out)))))

(defn- read-records [stream step init]
  ;; Split on NUL, not whitespace. Keep only complete records, even at a
  ;; buffer boundary. A repository controls the size of its own index.
  (let [reader (io/reader stream :encoding "UTF-8")
        buf (char-array 8192)
        tail (StringBuilder.)]
    (loop [state init]
      (let [n (.read reader buf)]
        (cond
          (or (reduced? state) (> (.length tail) 8192))
          (do (.transferTo reader (java.io.Writer/nullWriter)) ::too-large)
          (neg? n) (if (zero? (.length tail)) state ::incomplete)
          :else
          (let [chunk (.append tail buf 0 n)]
            (recur (loop [from 0, acc state]
                     (let [end (.indexOf chunk "\u0000" (int from))]
                       (if (or (reduced? acc) (neg? end))
                         (do (.delete chunk 0 (int from)) acc)
                         (recur (inc end) (step acc (.substring chunk (int from) end)))))))))))))

(defn- read-paths [stream]
  (let [paths (read-records stream (fn [acc path]
                                     (if (< (count acc) 100000)
                                       (conj! acc path)
                                       (reduced ::too-large)))
                            (transient []))]
    (if (keyword? paths) ::too-large (persistent! paths))))

(defn- listing [{:keys [exit stdout]}]
  (when (zero? exit)
    (when (= stdout ::too-large)
      (throw (ex-info "File list exceeds 100,000 entries or contains a path over 8 KiB." {})))
    stdout))

(defn- status-record [{:keys [source?] :as state} record]
  ;; A type 2 entry consumes a second, arbitrary NUL-delimited source path.
  (cond
    source? (dissoc state :source?)
    (str/starts-with? record "# branch.head ") (assoc state :branch (subs record 14))
    (str/starts-with? record "# branch.oid ") (assoc state :oid (subs record 13))
    (str/starts-with? record "2 ") (assoc (update state :changed inc) :source? true)
    (#{\1 \u \?} (first record)) (update state :changed inc)
    :else state))

(defn- read-status [stream]
  (let [{:keys [branch oid changed source?]} (read-records stream status-record {:changed 0})
        label (if (= branch "(detached)") (some-> oid (subs 0 7)) branch)]
    (when-not (or source? (str/blank? label))
      {:branch label :changed changed})))

(defn status [workspace]
  (try
    ;; Even status can run a clean filter while comparing worktree contents.
    (when-let [keys (listing (git workspace ["config" "--includes" "--name-only" "-z" "--list"] read-paths))]
      (when-not (some #(re-matches #"(?s)filter\..*\.(clean|process)" %) keys)
        (let [{:keys [exit stdout]}
              (git workspace ["--no-optional-locks" "-c" "core.hooksPath=/dev/null"
                              "status" "--porcelain=v2" "-z" "--branch" "--no-ahead-behind"
                              "--untracked-files=all" "--ignore-submodules=all" "--renames"]
                   read-status)]
          (when (zero? exit) stdout))))
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn- files [workspace flags paths]
  (git workspace (concat ["ls-files" "-z" "--exclude-standard"] flags ["--"] paths) read-paths))

(defn- no-repository? [{:keys [exit err]}]
  ;; A Git permission or index error is not permission to list ignored files.
  (and (= 128 exit) (str/starts-with? (str err) "fatal: not a git repository (or any of the parent directories)")))

(defn candidates [workspace]
  (let [result (files workspace ["--cached" "--others"] ["."])]
    (if (no-repository? result)
      (let [paths (listing (host/inspect {:workspace workspace :read-stdout read-paths}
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
     (throw (ex-info "Search for one literal line of text, up to 4096 characters." {:argument true})))
   (when-not (and (string? path) (not (str/blank? path)) (<= (count path) 4096)
                  (not (str/starts-with? path "/")) (not (str/includes? path "\u0000"))
                  (not-any? #{".." ".git"} (str/split (str/lower-case path) #"/")))
     (throw (ex-info "Search inside the workspace with a relative path." {:argument true})))
   (let [run #(git workspace ["grep" % "--exclude-standard" "--no-textconv" "--no-ext-grep"
                              "--no-color" "--no-heading" "--no-break" "--column" "-I" "-H" "-n" "-z" "-F"
                              "-e" text "--" path] (fn [in] (search/read-matches in text)))
         result (run "--untracked")
         {:keys [exit stdout out err cut?]} (if (no-repository? result) (run "--no-index") result)]
     (when-not (and (#{0 1} exit) stdout (str/blank? out))
       (throw (ex-info (or (not-empty (str/trim out)) "Search did not finish.") {})))
     ;; Git skips what it cannot read and still exits with 0 or 1. Its other
     ;; warnings, such as one about .gitattributes, do not mean a skipped file.
     (cond-> stdout
       (or cut? (re-find #"(?m)^(error: |warning: could not open directory )" (str err))) (assoc :truncated? true)))))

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
