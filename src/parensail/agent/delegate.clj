(ns parensail.agent.delegate
  "Agents that the main agent starts. A reader uses the same directory and cannot
  change it. A writer has a worktree and a branch of its own, so no two agents
  edit the same files. The main agent reviews its commits and merges them."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.loop :as agent]
            [parensail.agent.capacity :as capacity]
            [parensail.agent.compaction :as compaction]
            [parensail.workspace.git :as git]
            [parensail.agent.guidance.rules :as rules]
            [parensail.session.history :as history]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl])
  (:import [java.io File]
           [java.lang ProcessHandle]
           [java.util.concurrent CancellationException ExecutionException]))

(def default-limit "Agents at a time. Each has a JVM of its own." 8)
(def ^:private reader-requests 60)
(def ^:private writer-requests 200)

(defn limit [{:keys [agents]}]
  (let [n (when (map? agents) (:limit agents))]
    (when-not (or (nil? n) (pos-int? n)) (throw (ex-info "Expected a positive integer for :agents {:limit n}." {})))
    (or n default-limit)))

(defn- answer
  "Runs one agent to its end. It has no way to ask anyone, so nothing outside
  its sandbox is available. Its loop runs in the core as released, so a live
  change to the main agent's loop cannot influence its reviewers."
  [{:keys [connection guidance progress! rules] :as settings}
   {:keys [model effort task workspace operations read-only? note requests history prepare context]
    :or {history [] prepare identity} :as options}]
  (with-open [worker (repl/start workspace (select-keys options [:read-only? :operations :git :home :executables]))]
    (let [due (rules/watcher rules)
          measured (atom (:measured context))
          held (atom context)
          notes (atom nil)
          complete (fn [options]
                     (let [complete (provider/completer (merge {:connection connection :model model :effort effort :emit (constantly nil)} options))]
                       (fn [tool messages] (complete tool (prepare messages)))))
          session {:workspace workspace :model model :guidance guidance :operations operations
                   :read-only? read-only? :turn-limit requests :live-note note :unattended? true
                   :on-request (fn [_] (progress! nil))
                   :evaluate (fn [code title _]
                               (when title (progress! title))
                               (or (:text (due code)) (repl/evaluate worker code)))}
          window (compaction/keep-in-window {:messages (conj history {:role "user" :content task}) :context #(deref held) :update! #(swap! held %)
                                             :job notes :capacity (capacity/of settings model measured)
                                             :complete (complete {:measured measured}) :summarize (complete nil)})]
      (try (:content (peek (agent/run (merge session window) history task)))
           (finally (compaction/stop! notes))))))

(defn- read-task [{:keys [workspace operations-in] :as settings} request]
  (answer settings (assoc request :workspace workspace :read-only? true :operations (operations-in workspace) :requests reader-requests)))

(defn aside
  "Answers a :task from the :history of a conversation, which does not change.
  :prepare makes its messages ready for the model. It can look things up in the
  workspace as a reader does."
  [settings request]
  (read-task (assoc settings :progress! (constantly nil)) request))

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

(defn started
  "When a process started. With its number this tells it from a later one."
  [pid]
  (-> (ProcessHandle/of pid) (.flatMap #(.startInstant (.info ^ProcessHandle %))) (.map str) (.orElse nil)))

(defn- record! [folder {:keys [dir branch]} project]
  (let [pid (.pid (ProcessHandle/current))]
    (spit (io/file folder "agent.edn") (pr-str {:pid pid :started (started pid) :project project :dir dir :branch branch}))))

(defn leftovers
  "Where agents of this project left work that no commit has, because Git refused
  it or the process ended too early. One line for each."
  [settings project]
  (vec (for [^File folder (sort (.listFiles (worktrees settings)))
             :let [file (io/file folder "agent.edn")
                   {:keys [pid dir branch] :as found} (try (edn/read-string (slurp file)) (catch Exception _ nil))]
             :when (and (= project (:project found)) (not= (:started found) (started pid)))
             :let [there? (.exists (io/file dir))]
             ;; The person removed the worktree.
             :when (or there? (do (io/delete-file file true) (.delete folder) false))]
         (str "An agent left unfinished work in " dir " (branch " branch "). Ask me to look at it, or delete it with git worktree remove --force."))))

(defn- explain [^Throwable e]
  (or (when (instance? clojure.lang.ExceptionInfo e) (ex-message e)) (.getSimpleName (class e))))

(defn- finish-writing!
  "Commits what is left in the worktree, then deletes it. If Git refuses the
  commit, the worktree stays, because nothing else has that work."
  [{:keys [workspace]} {:keys [folder dir branch] :as worktree} access]
  (let [problem (try (let [{:keys [exit out err]} (host/project (assoc access :workspace dir) "/bin/sh" "-c" save-rest "sh" branch)]
                       (when-not (zero? exit) (str/trim (str out err))))
                     (catch Exception e (explain e)))
        signing (:git access)]
    (when (realized? signing) ((:close! @signing)))
    ;; The sandbox deletes the files.
    (when-not problem (process/discard! folder))
    (cond-> (try (git/finish-worktree! workspace worktree)
                 (catch clojure.lang.ExceptionInfo e {:branch nil :commits [] :note (str "look at the branch " branch ": " (ex-message e))}))
      problem (assoc :worktree dir :uncommitted problem))))

(defn- place [{:keys [also worktree note] :as result}]
  (let [branches (for [{:keys [branch commits]} (cons result also) :when branch]
                   (str (count commits) (if (= 1 (count commits)) " commit" " commits") " on " branch))]
    (str/join " · " (or (seq (concat branches
                                     (when worktree [(str "work that Git did not commit is in " worktree)])
                                     (when note [note])))
                        ["no changes"]))))

(defn- write-task [{:keys [workspace operations-in home executables command-timeout-seconds event! jobs] :as settings} id request]
  (let [finished (promise)
        finish! (fn [f]
                  ;; A stop interrupts the caller, but not this thread. settle! waits for it.
                  (Thread/startVirtualThread #(deliver finished (try (f) (catch Throwable e {:branch nil :commits [] :note (explain e)})))))
        branch (str "parensail/" (subs id 0 8))
        _ (history/shared-directory! settings)
        folder (str (doto (io/file (worktrees settings) (subs id 0 8)) .mkdirs))
        worktree (try (assoc (git/add-worktree! workspace folder branch) :folder folder)
                      (catch Exception e (process/discard! folder) (throw e)))
        dir (:dir worktree)
        access {:git (delay (git/open dir)) :home home :executables executables :command-policy (:command-policy settings)}
        run (fn [& args] (apply host/project (assoc access :workspace dir :command-timeout-seconds command-timeout-seconds) args))]
    (record! folder worktree (git/project workspace))
    (swap! jobs vary-meta assoc-in [::writers (subs id 0 8)] {:finished finished :dir dir})
    (let [[report error] (try [(answer settings
                                       (merge request access
                                              {:workspace dir :requests writer-requests
                                               :operations (assoc (operations-in dir) "project/run"
                                                                  {:usage "(project/run command & args) runs offline in the sandbox. Returns :exit and :out." :invoke run})
                                               :note (str "You are alone in a separate Git worktree, on the branch " branch ". Commit your work there."
                                                          " Do not use git stash, because all worktrees share it. Files that Git ignores are deleted at the end."
                                                          " Nobody can answer questions. End with what you changed, how you checked it and what is open.")}))]
                              (catch Throwable e [nil e]))]
      (finish! (fn []
                 (let [{:keys [also] :as result} (finish-writing! settings worktree access)]
                   ;; tidy! deletes these. Another branch can be the person's.
                   (swap! jobs vary-meta update ::branches (fnil into #{}) (filter #(str/starts-with? % branch)) (keep :branch (cons result also)))
                   ;; At the end of a session, settle! tells this.
                   (when-not (::closing (meta @jobs))
                     (event! {:type :notice
                              :text (str "Agent " (subs id 0 8) (cond (nil? error) " finished" (contains? @jobs id) " failed" :else " stopped")
                                         " · " (place result))}))
                   result)))
      (let [result @finished]
        (if error
          (throw (ex-info (str (explain error) " Its work: " (place result) ".") {} error))
          (merge {:report report} result))))))

(defn tidy!
  "Deletes the branches of finished agents that the main agent has merged."
  [workspace jobs]
  (when-let [branches (seq (::branches (meta @jobs)))]
    (let [gone (into #{} (filter #(git/delete-merged! workspace %)) branches)]
      (swap! jobs vary-meta update ::branches #(into #{} (remove gone) %)))))

(defn settle!
  "At the end of a session, waits until stopped agents have saved their work and
  tells where work is that nobody has merged. A hook or a signature can take
  long, so the wait has an end."
  [workspace jobs event!]
  (swap! jobs vary-meta assoc ::closing true)
  (let [end (+ (System/currentTimeMillis) 30000)
        writers (vec (for [[id {:keys [finished dir]}] (::writers (meta @jobs))]
                       [id dir (deref finished (max 0 (- end (System/currentTimeMillis))) nil)]))
        _ (try (tidy! workspace jobs) (catch clojure.lang.ExceptionInfo _ nil))
        open? (set (::branches (meta @jobs)))]
    (doseq [[id dir {:keys [also worktree note] :as result}] writers
            :let [branches (filter #(open? (:branch %)) (cons result also))]]
      (cond
        (nil? result) (event! {:type :notice :text (str "Agent " id " did not finish saving. Its work is in " dir)})
        (or (seq branches) worktree note)
        (event! {:type :notice :text (str "Agent " id " · not merged: " (place {:also branches :worktree worktree :note note}))})))))

(defn- cancel-job! [jobs id job]
  ;; Completion may win the race with cancel. Leave that report for await.
  (future-cancel job)
  (when (future-cancelled? job)
    (swap! jobs dissoc id)))

(defn cancel!
  "Stops this session's running agents and invalidates pending approvals.
  Finished reports remain collectable. New agents use the next generation."
  [jobs]
  ;; Metadata keeps generation changes atomic with registration, without
  ;; adding a synthetic entry to (jobs) or counting it against the limit.
  (let [[before _] (swap-vals! jobs vary-meta assoc ::generation (Object.))]
    (doseq [[id {:keys [job]}] before]
      (cancel-job! jobs id job))))

(defn- check-capacity [entries limit]
  (when (>= (count entries) limit)
    (throw (ex-info (str "Await an agent before starting another (limit " limit ").") {}))))

(defn- register! [jobs generation {:keys [event!] :as settings} {:keys [model task write?] :as request}]
  ;; The future must be visible to cancel! before it can open a worker.
  (let [id (str (random-uuid))
        ready (promise)
        progress! (fn [title]
                    (swap! jobs (fn [entries]
                                  (if (contains? entries id)
                                    (update entries id #(if title (assoc % :doing title) (update % :requests (fnil inc 0))))
                                    entries))))
        settings (assoc settings :progress! progress! :jobs jobs)
        job (future (when @ready
                      (if write?
                        (write-task settings id request)
                        (let [report (read-task settings request)]
                          (event! {:type :notice :text (str "Agent " (subs id 0 8) " finished")})
                          report))))]
    (try
      (swap! jobs (fn [entries]
                    (when-not (identical? generation (::generation (meta entries)))
                      (throw (ex-info "Agent cancelled." {:cancelled true})))
                    (check-capacity entries (limit settings))
                    (assoc entries id {:model model :task task :write? write? :job job})))
      (deliver ready true)
      id
      (finally (deliver ready false)))))

(defn- collect! [jobs event! id]
  (let [{:keys [job model]} (get @jobs id)]
    (try
      (event! {:type :status :text (str "Waiting for " model)})
      (let [report @job]
        (swap! jobs dissoc id)
        report)
      (catch InterruptedException e
        (cancel-job! jobs id job)
        (throw e))
      (catch CancellationException _
        (swap! jobs dissoc id)
        (throw (ex-info "Agent cancelled." {:cancelled true})))
      (catch ExecutionException e
        (swap! jobs dissoc id)
        (throw (ex-info (str "The agent failed: " (explain (or (ex-cause e) e))) {} e))))))

(defn operations [{:keys [workspace approve event! model-now] :as settings} jobs]
  {"agent/spawn"
   {:usage (str "(agent/spawn {:task \"...\"}) starts an agent that can only read, for research or an independent review; returns its id."
                " {:write true} gives it a branch and a worktree from HEAD, for work that does not depend on yours."
                " Options: :model id, :effort level. It sees only the task text, so include paths, constraints and how to check the result.")
    :invoke (fn spawn
              ([task options] (spawn (assoc options "task" task)))
              ([{:strs [model task write effort]}]
               (let [model (or model (when model-now (model-now)))]
                 (when-not (every? #(and (string? %) (not (str/blank? %))) [model task])
                   (throw (ex-info "Supply a :task and a :model ID as text." {})))
                 (when-not (or (nil? effort) (string? effort)) (throw (ex-info "Supply :effort as text." {})))
                 (let [entries @jobs
                       generation (::generation (meta entries))
                       write? (true? write)]
                   (check-capacity entries (limit settings))
                   (host/approve! approve {:agent task :model model :write? write? :workspace workspace})
                   (let [id (register! jobs generation settings {:model model :effort effort :task task :write? write?})]
                     (event! {:type :status :text (str "Agent started: " model)})
                     id)))))}
   "agent/await"
   {:usage (str "(agent/await id) waits for an agent and returns its report. After {:write true} it returns :report, :branch, :commits and :files:"
                " read the diff with git, then merge the branch. A merged branch is deleted after your reply."
                " Commits on other branches are in :also. If Git refused a commit, :uncommitted tells why and :worktree has the files.")
    :invoke (fn [id]
              (when-not (contains? @jobs id) (throw (ex-info "Unknown or already collected agent." {})))
              (collect! jobs event! id))}
   "agent/list"
   {:usage "(agent/list) running and finished agents with their last action"
    :invoke (fn [] (mapv (fn [[id {:keys [model task write? job requests doing]}]]
                           (cond-> {:id id :model model :task task :write (boolean write?) :done (realized? job) :requests (or requests 0)}
                             doing (assoc :doing doing)))
                         @jobs))}})
