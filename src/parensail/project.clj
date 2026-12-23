(ns parensail.project
  "Local inspection for the editor, not a grant to the model. All subprocesses
  run in the read-only project sandbox, including Git configured by the repo."
  (:require [clojure.string :as str]
            [parensail.host :as host]))

(defn- git [workspace args]
  (apply host/project {:workspace workspace :read-only? true}
         "git" "--no-pager" "--literal-pathspecs" "-c" "core.fsmonitor=false" args))

(defn- files [workspace flags paths]
  (let [{:keys [out exit]} (git workspace (concat ["ls-files" "-z" "--exclude-standard"] flags ["--"] paths))]
    ;; The command output cap may cut a final pathname short.
    (when (zero? exit) (mapv second (re-seq #"([^\u0000]+)\u0000" out)))))

(defn candidates [workspace]
  (files workspace ["--cached" "--others"] ["."]))

(defn diff [workspace path]
  (let [paths (if path [path] [])
        untracked (files workspace ["--others"] paths)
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
