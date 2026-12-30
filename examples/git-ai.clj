;; For saved chats only. Review this file, copy it beside config.edn and set
;; :hooks-file "git-ai.clj". If you have a hooks file already, keep that setting and end
;; your file with this. Do not use merge, which drops one of two functions for an event:
;; (parensail.hooks/compose
;;  {:before-call ...} ; your own map
;;  (parensail.hooks/read-hooks (java.io.File. "/absolute/path/to/git-ai.clj")))
;; Keep your trusted copy outside the workspace. Remove the hook to turn it off.
;;
;; Use Git AI 1.7.8 or later on PATH, in local mode (signed out, prompt_storage
;; local and telemetry_oss off). Git AI, not this hook, writes notes on commit. Its
;; service can also sync notes on push. Use a local-only repository if the notes
;; must not leave your machine. This hook neither installs it nor runs a push.
;;
;; Only paths and IDs go to Git AI. It reads the files itself. Its agent-v1 preset
;; has no per-call effort field. The session ID names the chat with that setting.
;; Use an editor that reports your own changes to Git AI. This hook never says
;; who made changes between cells. Git AI can infer that untracked lines beside
;; an agent's lines are also the agent's. Commit separately from the cell that
;; edits. Changes outside the workspace or across a change of HEAD are not tracked.
;; Git AI needs to see the commit. The sandbox does not give Git access to its
;; service. A helper's temporary worktree may be gone before Git AI checks again.
;; To check a commit made with Git AI active, run git-ai stats or git-ai blame.
(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[parensail.platform.program :as program]
         '[parensail.workspace.host :as host])
(import '[java.lang ProcessBuilder$Redirect]
        '[java.nio.file Files LinkOption NoSuchFileException]
        '[java.nio.file.attribute BasicFileAttributes])

(def git-ai
  (some (fn [dir]
          (let [file (io/file dir "git-ai")]
            (when (and (.isAbsolute file) (.isFile file) (.canExecute file)) (str file))))
        (str/split (or (System/getenv "PATH") "") #":")))

(defn checkpoint! [root payload]
  (let [builder (host/command root [git-ai "checkpoint" "agent-v1" "--hook-input" "stdin"])
        process (program/converse! (doto builder
                                     (.redirectOutput ProcessBuilder$Redirect/DISCARD)
                                     (.redirectError ProcessBuilder$Redirect/DISCARD)))]
    (try
      (with-open [out (io/writer (.getOutputStream process) :encoding "UTF-8")]
        (json/write payload out))
      (when-not (zero? (.waitFor process))
        (throw (ex-info "Git AI did not save the checkpoint. Check git-ai bg status." {})))
      (finally (.destroyForcibly process)))))

(defn git [dir & args]
  (let [command (into ["git" "--no-optional-locks" "-c" "core.hooksPath=/dev/null" "-c" "core.fsmonitor=false" "-c" "safe.bareRepository=explicit"] args)
        {:keys [exit stdout]} (host/execute (host/command dir command) {:read-stdout slurp} 5)]
    (when (zero? exit) stdout)))

(def no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn stamp [root path]
  ;; A tracked directory can also have become a link. Do not give Git AI a
  ;; name that now leads elsewhere, even when Git reports a deletion.
  (let [file (io/file root path)]
    (when (= file (.getCanonicalFile file))
      (try
        (let [attrs (Files/readAttributes (.toPath file) BasicFileAttributes no-links)]
          (when (.isRegularFile attrs) [(.fileKey attrs) (.size attrs) (.lastModifiedTime attrs)]))
        (catch NoSuchFileException _ :deleted)))))

(defn snapshot [workspace root]
  ;; Look only at dirty paths. A shell command, Java or another REPL function
  ;; can write a file just as file/edit can. Never guess paths from the code.
  (let [status (or (git workspace "status" "--porcelain=v2" "-z" "--branch" "--no-ahead-behind"
                        "--no-renames" "--ignore-submodules=all" "-uall" "--" ".")
                   (throw (ex-info "Git could not list the changes. Run git status in the workspace." {})))
        [head & records] (str/split status #"\u0000")]
    {:head head
     :files (into {} (for [row records
                           :let [path (case (first row)
                                        \? (subs row 2)
                                        \1 (last (str/split row #" " 9))
                                        nil)
                                 mark (when path (stamp root path))]
                           :when mark]
                       [path mark]))}))

(defn edited! [{:keys [workspace session model agent-session]} root before]
  (let [{:keys [head files]} (snapshot workspace root)
        earlier (:files before)
        changed? #(and (not= (earlier %) (files %)) (or (files %) (stamp root %)))
        paths (into [] (comp (distinct) (filter changed?)) (concat (keys earlier) (keys files)))]
    (when (and (= head (:head before)) (seq paths))
      (checkpoint! root {:type "ai_agent" :repo_working_dir root :edited_filepaths paths
                         :agent_name "parensail" :model model :conversation_id (or agent-session session)}))))

;; If two cells overlap, neither can tell who changed a file in this checkout.
;; Do not let the last one to finish claim both changes. Writers in other
;; worktrees are independent.
(def running (atom {}))

(defn leave! [root]
  (swap! running (fn [all]
                   (if (= 1 (get-in all [root :count]))
                     (dissoc all root)
                     (update-in all [root :count] dec)))))

(defn observe [{:keys [workspace saved? notice!] :as context}]
  (when saved?
    (when-let [root (some-> (git workspace "rev-parse" "--show-toplevel") str/trim-newline)]
      (let [now (swap! running update root (fn [active] {:count (inc (:count active 0)) :alone? (nil? active)}))]
        (try
          (if (get-in now [root :alone?])
            (let [{:keys [files] :as before} (snapshot workspace root)]
              (when (seq files)
                (checkpoint! root {:type "human" :repo_working_dir root :will_edit_filepaths (keys files)}))
              (fn [outcome]
                (try
                  (when (and (= :succeeded outcome) (get-in @running [root :alone?]))
                    (edited! context root before))
                  (finally (leave! root)))))
            (do (notice! "Git AI skipped overlapping cells in this checkout. Run them one at a time to tell their changes apart.")
                (fn [_] (leave! root))))
          (catch Throwable e (leave! root) (throw e)))))))

(if git-ai {:on-cell observe} {})
