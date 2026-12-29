(ns parensail.agent.worktree
  "The place where an agent that writes does its work: a Git worktree with a
  branch of its own. Its commits reach the main agent as that branch."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.once :refer [once]]
            [parensail.platform :as platform]
            [parensail.session.history :as history]
            [parensail.workspace.git :as git]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process])
  (:import [java.io File]
           [java.lang ProcessHandle]))

(def ^:private save-rest
  "Takes the agent's branch. On another branch, which can be the person's, the
  commit must not move it."
  "git add -A || exit 1
   git diff --cached --quiet && exit 0
   on=$(git symbolic-ref -q HEAD)
   [ -z \"$on\" ] || [ \"$on\" = \"refs/heads/$1\" ] || git switch -q --detach || exit 1
   git commit -q -m 'Save unfinished work of an agent'")

;; A worktree lies with the saved chats, not with temporary files, because its
;; work must survive the end of this process. agent.edn beside it tells whose it is.

(defn- worktrees ^File [settings] (io/file (history/shared-directory settings) "worktrees"))

(defn- record! [folder {:keys [dir branch]} project]
  (let [pid (.pid (ProcessHandle/current))]
    (spit (io/file folder "agent.edn") (pr-str {:pid pid :started (platform/started pid) :project project :dir dir :branch branch}))))

(defn leftovers
  "Where agents of this project left work that no commit has, because Git refused
  it or the process ended too early. One line for each."
  [settings project]
  (vec (for [^File folder (sort (.listFiles (worktrees settings)))
             :let [file (io/file folder "agent.edn")
                   {:keys [pid dir branch] :as found} (try (edn/read-string (slurp file)) (catch Exception _ nil))]
             :when (and (= project (:project found)) (not (process/runs? pid (:started found))))
             :let [there? (.exists (io/file dir))]
             ;; The person removed the worktree.
             :when (or there? (do (io/delete-file file true) (.delete folder) false))]
         (str "An agent left unfinished work in " dir " (branch " branch "). Ask me to look at it, or delete it with git worktree remove --force."))))

(defn access
  "What commands in a worktree can use. Close it with close-access!."
  [{:keys [home executables command-policy command-timeout-seconds]} {:keys [dir]}]
  {:workspace dir :git (once #(git/open dir)) :home home :executables executables :command-policy command-policy
   :command-timeout-seconds command-timeout-seconds})

(defn close-access! [{:keys [git]}]
  (when (realized? git) ((:close! @git))))

(defn open!
  "Returns the worktree of an agent. After a crash or a question the one that it
  had is still there."
  [{:keys [workspace] :as settings} id {:keys [folder dir] :as before}]
  (let [project (git/project workspace)]
    (if (and before (.exists (io/file dir)))
      (do (record! folder before project) before)
      (let [_ (history/shared-directory! settings)
            folder (str (doto (io/file (worktrees settings) id) .mkdirs))
            worktree (try (assoc (git/add-worktree! workspace folder (str "parensail/" id)) :folder folder)
                          (catch Exception e (process/discard! folder) (throw e)))]
        (record! folder worktree project)
        worktree))))

(defn save!
  "Commits what is left in a worktree, then deletes it. If Git refuses the commit,
  the worktree stays, because nothing else has that work. Returns what the agent
  did, for the main agent."
  [{:keys [workspace] :as settings} {:keys [folder dir branch] :as worktree}]
  (let [access (access settings worktree)
        problem (try (let [{:keys [exit out err]} (host/project access "/bin/sh" "-c" save-rest "sh" branch)]
                       (when-not (zero? exit) (str/trim (str out err))))
                     (catch Exception e (process/explain e))
                     (finally (close-access! access)))]
    ;; The sandbox deletes the files.
    (when-not problem (process/discard! folder))
    (cond-> (try (git/finish-worktree! workspace worktree)
                 (catch Exception e {:branch nil :commits [] :note (str "look at the branch " branch ": " (process/explain e))}))
      problem (assoc :worktree dir :uncommitted problem))))

(defn summary
  "Where the work of an agent is, in a few words."
  [{:keys [also worktree note] :as result}]
  (let [branches (for [{:keys [branch commits]} (cons result also) :when branch]
                   (str (count commits) (if (= 1 (count commits)) " commit" " commits") " on " branch))]
    (str/join " · " (or (seq (concat branches
                                     (when worktree [(str "work that Git did not commit is in " worktree)])
                                     (when note [note])))
                        ["no changes"]))))

