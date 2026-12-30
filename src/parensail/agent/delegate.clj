(ns parensail.agent.delegate
  "Agents that the main agent starts. A reader uses the same directory and cannot
  change it. A writer has a worktree and a branch of its own, so no two agents
  edit the same files. The main agent reviews its commits and merges them.

  An agent works in turns. It reports by itself when it ends or has a question,
  and a message to it starts the next turn. Its transcript and what the chat knows
  about it are on disk, so it goes on after a crash of this process."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.capacity :as capacity]
            [parensail.agent.compaction :as compaction]
            [parensail.agent.guidance.rules :as rules]
            [parensail.agent.jobs :as jobs]
            [parensail.agent.loop :as agent]
            [parensail.agent.rights :as rights]
            [parensail.agent.worktree :as worktree]
            [parensail.config :as config]
            [parensail.hooks :as hooks]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl]
            [parensail.session.activity :as activity]
            [parensail.session.history :as history]
            [parensail.session.ledger :as ledger]
            [parensail.session.media :as media]
            [parensail.session.transcript :as transcript]
            [parensail.workspace.git :as git]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process])
  (:import [java.io Closeable]))

(def default-limit "Agents that run at a time. Each has a JVM of its own." 8)
(def ^:private default-requests "Model requests of one turn. Then the agent reports what it has." 200)
(def ^:private kept-limit "Agents at rest that a chat still knows." 64)

(defn limit [{:keys [agents]}]
  (let [n (when (map? agents) (:limit agents))]
    (when-not (or (nil? n) (pos-int? n)) (throw (ex-info "Expected a positive integer for :agents {:limit n}." {})))
    (or n default-limit)))

(defn running? [{:keys [state]}] (= :running state))

;; One turn

(def ^:private ^:dynamic *attached* "The images of the cell that this thread serves." nil)
(def ^:private ^:dynamic *unhandled* "Whether a command failed without the cell dealing with it." nil)

(defn- look!
  "Lets an agent see an image with the result of its cell, as the main agent does."
  [images image]
  (media/attach! images *attached* image))

(defn- evaluate! [worker code]
  (binding [*attached* (atom [])]
    (let [result (repl/evaluate worker code)
          images @*attached*]
      (if (seq images) (assoc (if (string? result) {:content result} result) :images images) result))))

(defn- answer
  "Runs one turn after history and returns its :messages, and the :context that the
  next turn needs to send the same start. The loop runs in the core as released, so
  a live change to the main agent's loop cannot influence its reviewers."
  [{:keys [connection guidance rules hooks meter] :as settings}
   {:keys [model effort task workspace operations read-only? note requests history images context progress! trouble! checkpoint! steer! stop?]
    :or {history [] progress! (constantly nil) trouble! (constantly nil)} :as options}]
  (with-open [^Closeable worker (repl/start workspace (assoc (select-keys options [:read-only? :git :home :executables])
                                                             :image! #(look! images (media/prepare %))
                                                             :event! (when (and (:cells hooks) (not read-only?))
                                                                       #(when (= :unhandled (:type %)) (vreset! *unhandled* true)))
                                                             :operations (hooks/around hooks (constantly true) operations)))]
    (let [due (rules/watcher rules)
          measured (atom (:measured context))
          held (atom context)
          notes (atom nil)
          now #(assoc @held :measured @measured)
          complete (fn [{:keys [observe] :as options}]
                     (let [complete (activity/beside meter [:helpers]
                                                     (fn [count!]
                                                       (provider/completer (merge {:connection connection :model model :effort effort :price (config/price settings model)
                                                                                   :emit (constantly nil)}
                                                                                  options
                                                                                  {:observe (fn [event] (count! event) (when observe (observe event)))}))))]
                       (fn [tool messages] (complete tool (media/for-model images messages)))))
          ask-model (complete {:measured measured :observe #(when (#{:retry :notice} (:type %)) (trouble! %))})
          session {:workspace workspace :model model :guidance guidance :operations operations
                   :read-only? read-only? :turn-limit requests :live-note note :unattended? true
                   ;; Only an agent's own transcript keeps its start.
                   :context (when checkpoint! (select-keys context [:start :told :cut]))
                   :on-request (fn [{:keys [start told]}]
                                 (when start (swap! held assoc :start start :told (when (not= start told) told)))
                                 (progress! nil))
                   :steer! steer! :stop? stop?
                   :evaluate (fn [code title _]
                               (when title (progress! title))
                               (or (:text (due code))
                                   (hooks/refusal hooks "repl" [code])
                                   (if (and (:cells hooks) (not read-only?))
                                     (binding [*unhandled* (volatile! false)]
                                       (hooks/in-cell! hooks (assoc (select-keys options [:workspace :model :effort :agent-id :agent-session])
                                                                    :cell (str (random-uuid)))
                                                       #(or (:failed %) @*unhandled*) #(evaluate! worker code)))
                                     (evaluate! worker code))))}
          window (compaction/keep-in-window {:messages (conj history {:role "user" :content task}) :context #(deref held) :update! #(swap! held %)
                                             :job notes :images #(media/room-used images %) :capacity (capacity/of settings model measured (constantly nil))
                                             :complete (fn [tool messages] (try (ask-model tool messages) (finally (trouble! nil))))
                                             ;; The agent does not wait for its notes, so their failures are not its trouble.
                                             :summarize (complete nil)
                                             ;; The first message is the system prompt.
                                             :checkpoint! (when checkpoint! #(checkpoint! {:messages (subvec % 1) :context (now)}))})]
      (try {:messages (subvec (agent/run (merge session window) history task) 1) :context (now)}
           (finally (compaction/stop! notes))))))

(defn aside
  "Answers a :task from the :history of a conversation, which does not change.
  :images holds what its messages refer to. It can look things up in the workspace
  as a reader does."
  [{:keys [workspace operations-in] :as settings} request]
  ;; What it looks at must not stay in the conversation.
  (:content (peek (:messages (answer settings (assoc (update request :images #(assoc % :own (atom @(:own %)))) :workspace workspace :read-only? true :operations (operations-in workspace)
                                                     :requests default-requests))))))

;; What the chat knows about its agents. The roster maps an ID to an agent. Its
;; metadata tells whether the chat closes.

(def ^:private fleeting "Belongs to this process." [:thread :ended :log :images :told? :doing])

(defn- change!
  "Applies f to an agent, and saves the agent."
  [{:keys [roster ledger]} id f & args]
  (locking roster
    (let [entry (get (apply swap! roster update id f args) id)]
      (ledger/put! ledger :agents id (apply dissoc entry fleeting))
      entry)))

(defn- known [{:keys [roster]} id]
  (or (get @roster id) (throw (ex-info "Unknown agent. See (agent/list)." {}))))

(defn- take-messages!
  "What the main agent sent since the last round, or nil."
  [{:keys [roster]} id]
  (let [[before] (swap-vals! roster update id dissoc :inbox)]
    (not-empty (str/join "\n\n" (get-in before [id :inbox])))))

;; The transcript

(defn- transcripts [{:keys [workspace] :as settings}]
  {:workspace workspace :state-dir (io/file (history/shared-directory settings) "agents") :global-resume? true})

(defn- log!
  "Changes a transcript: its :messages, its :context, or the :pending text that starts a turn."
  [{:keys [model effort task]} log store changes]
  (let [state (swap! log merge changes)]
    (when store (history/save! store (assoc state :model model :effort effort :name (history/title {:name task}))))))

(defn- with-log
  "Calls f with the open transcript, or with nil if chats are not saved."
  [{:keys [ledger] :as env} {:keys [transcript]} f]
  (if ledger
    (with-open [store (history/open-session (transcripts env) transcript)] (f store))
    (f nil)))

(defn- messages [env {:keys [log transcript]}]
  (:messages (or (some-> log deref) (when transcript (history/read-snapshot (transcripts env) transcript)))))

;; A turn of an agent

(def ^:private common-note
  " If you need a decision that is not yours, ask with (agent/ask \"question\"). The main agent can also send you messages while you work.")

(defn- note [{:keys [write? id]}]
  (if write?
    (str "You are alone in a separate Git worktree, on the branch parensail/" id ". Commit your work there."
         " Do not use git stash, because all worktrees share it. Files that Git ignores are deleted at the end."
         " End with what you changed, how you checked it and what is open." common-note)
    (str "You work for another agent, which gets only your final answer." common-note)))

(defn- ask [question]
  {"agent/ask" {:usage "(agent/ask \"question\") asks the main agent. Your turn ends, and the answer is your next message. Say what you know and what you would do."
                :invoke (fn [text]
                          (when-not (and (string? text) (not (str/blank? text))) (throw (ex-info "Supply the question as text." {:argument true})))
                          (reset! question text)
                          "Asked. Your turn ends now.")}})

(defn- place!
  "Where the agent works, and what it can use there."
  [{:keys [workspace] :as env} {:keys [id write? place]}]
  (if-not write?
    {:workspace workspace :read-only? true}
    (let [{:keys [dir] :as place} (worktree/open! env id place)
          access (worktree/access env {:dir dir})]
      (change! env id assoc :place place)
      (assoc access :operations {"project/run" {:usage "(project/run command & args) runs offline in the sandbox. Returns :exit and :out."
                                                :invoke (partial host/project access)}}))))

(defn- trouble
  "A function for the :retry and :notice events of an agent's requests, and for nil when
  a request has ended. While a request fails, :doing of the agent has the reason. The
  person hears of the first failure and of each notice, but not of each try."
  [{:keys [roster event! controls]} id]
  (let [failing (volatile! nil)
        tell-person! #(event! {:type :notice :text (str "Agent " id " · " %)})]
    (fn [{:keys [type text]}]
      (case type
        ;; Its own text says how to stop the main agent, which does not stop this one.
        :notice (tell-person! (str "The provider has answered with the same server error for a long time. This may be permanent."
                                   " The agent goes on trying."
                                   (when controls (str " To stop it, use (stop-job " (pr-str id) ")."))
                                   " Check the model and the provider."))
        :retry (let [{:keys [model doing]} (get @roster id)
                     first? (nil? @failing)]
                 (when first? (vreset! failing {:doing doing}))
                 (swap! roster assoc-in [id :doing] text)
                 (when first? (tell-person! (str "Its requests to " model " fail · " text))))
        (when-let [{:keys [doing]} @failing]
          (vreset! failing nil)
          (swap! roster update id #(if doing (assoc % :doing doing) (dissoc % :doing))))))))

(defn- turn!
  "Runs one turn of an agent. Returns how it ended."
  [{:keys [roster operations-in] :as env} id text]
  (let [{:keys [model effort requests-limit log rights] :as entry} (get @roster id)
        question (atom nil)
        sent? (volatile! false)
        {:keys [workspace operations] :as place} (place! env entry)
        progress! (fn [title] (swap! roster update id #(if title (assoc % :doing title) (update % :requests (fnil inc 0)))))
        steer! (fn [] (when-let [text (take-messages! env id)] (vreset! sent? true) text))]
    (try
      (with-log env entry
        (fn [store]
          (when store (reset! log (select-keys (:snapshot store) [:messages :pending :context])))
          (let [{:keys [messages pending context]} @log
                images (if store (media/open-store (history/image-directory store) nil) (:images entry))
                extra (rights/open env rights id workspace #(look! images %))
                save! (fn [{:keys [messages] :as changes}]
                        ;; First, because the transcript refers to them.
                        (media/persist! images messages)
                        (log! entry log store (assoc changes :pending nil)))
                ;; A turn that ended before its first reply is not in the messages yet.
                text (str/join "\n\n" (remove nil? [pending text]))]
            (try
              (log! entry log store {:pending text})
              (let [done (answer env (merge place
                                            {:model model :effort effort :agent-id id :agent-session (:transcript entry)
                                             :requests requests-limit :history (vec messages) :context context
                                             :task text :note (note entry) :images images
                                             :operations (merge (operations-in workspace) operations (:operations extra) (ask question))
                                             :progress! progress! :trouble! (trouble env id) :steer! steer! :stop? #(some? @question)
                                             :checkpoint! (fn [changes]
                                                            (save! changes)
                                                            ;; Only now a message to the agent is in its transcript.
                                                            (when @sent? (vreset! sent? false) (change! env id identity)))}))]
                (save! done)
                (if-let [question @question]
                  {:state :asking :question question}
                  {:state :finished :report (:content (peek (:messages done)))}))
              (finally ((:close! extra)))))))
      (finally
        (when (:git place) (worktree/close-access! place))))))

(defn- save-work!
  "Commits what a writer did and removes its worktree."
  [env id]
  (when-let [{:keys [branch] :as place} (get-in @(:roster env) [id :place])]
    (let [{:keys [also uncommitted] :as result} (worktree/save! env place)]
      (change! env id #(cond-> (assoc % :result result)
                         ;; tidy! deletes these. Another branch can be the person's.
                         true (update :branches (fnil into #{}) (filter (fn [name] (str/starts-with? name branch))) (keep :branch (cons result also)))
                         (not uncommitted) (dissoc :place))))))

(defn- closing? [roster] (::closing (meta @roster)))

(defn- tell!
  "Tells the person and the main agent that an agent ended or has a question. Both
  get its own words, and the main agent gets them as news, not as a prompt."
  [{:keys [roster event! background]} id]
  (when-not (closing? roster)
    (let [{:keys [state report error result question write?]} (get @roster id)
          work (when (and write? result) (worktree/summary result))]
      (event! {:type :notice :text (str "Agent " id (if (= :asking state) " has a question" (str " " (name state)))
                                        (when-let [more (or question error work)] (str " · " more)))})
      ;; collect! can have returned the same to a cell just now.
      (locking roster
        (let [known? (:collected? (get @roster id))]
          (swap! roster assoc-in [id :told?] true)
          (if (= :asking state)
            (when-not known?
              (jobs/tell! background {:id id :text (str "Agent " id " asks: " question "\nAnswer it with (agent/send " (pr-str id) " \"text\").")}))
            (jobs/end! background id {:state state :out (str (or report error) (when work (str "\n\nIts work: " work)))} (boolean known?))))))))

(defn- rest!
  "Ends a turn, unless the main agent sent something that the agent has not read.
  Returns that text then."
  [{:keys [roster] :as env} id outcome]
  (locking roster
    (or (when (and (= :finished (:state outcome)) (not (:stopping? (get @roster id)))) (take-messages! env id))
        (do (change! env id #(cond-> (merge (dissoc % :doing :thread :stopping?) outcome) (:transcript %) (dissoc :log)))
            nil))))

(defn- work! [{:keys [roster] :as env} id text]
  (let [outcome (try (turn! env id text)
                     (catch Throwable e
                       ;; What a stop breaks on its way is no failure.
                       (if (or (instance? InterruptedException e) (:stopping? (get @roster id)))
                         {:state :stopped}
                         {:state :failed :error (process/explain e)})))]
    ;; A stop must not interrupt Git while it saves the work.
    (locking roster
      (swap! roster update id dissoc :thread)
      (Thread/interrupted))
    (when-not (= :asking (:state outcome)) (save-work! env id))
    (if-let [more (rest! env id outcome)]
      (do (swap! roster assoc-in [id :thread] (Thread/currentThread))
          (recur env id more))
      (tell! env id))))

(declare stop!)

(defn- row
  "An agent in the table of what runs."
  [{:keys [id task]}]
  {:id id :kind :agent :label (first (str/split-lines task))})

(defn- start-turn! [{:keys [roster background] :as env} id text]
  (let [ended (promise)
        thread (.unstarted (Thread/ofVirtual) ^Runnable (bound-fn [] (try (work! env id text) (finally (deliver ended true)))))
        entry (change! env id #(-> (merge {:log (atom {:messages [] :pending nil}) :images (media/open-store nil nil)} %)
                                   (dissoc :question :error :report :result :collected? :told?)
                                   (assoc :state :running :thread thread :ended ended)))]
    (jobs/untell! background id)
    (jobs/add! background (assoc (row entry) :progress #(get-in @roster [id :doing])
                                 :stop! (fn [] (stop! roster id) @ended)))
    (.start thread)))

;; What the session does with its agents

(defn- stop! [roster id]
  (locking roster
    (when (running? (get @roster id))
      (let [^Thread thread (get-in @roster [id :thread])]
        (swap! roster update id #(-> % (assoc :stopping? true) (dissoc :thread)))
        (when thread (.interrupt thread))))))

(defn cancel!
  "Stops the running agents of a session. Their work and transcripts stay."
  [roster]
  (run! #(stop! roster %) (keys @roster)))

(defn tidy!
  "Deletes the branches of agents at rest that the main agent has merged."
  [{:keys [workspace roster] :as env}]
  (doseq [[id {:keys [branches place] :as entry}] @roster
          :when (and (seq branches) (not place) (not (running? entry)))
          :let [gone (into #{} (filter #(git/delete-merged! workspace %)) branches)]
          :when (seq gone)]
    (change! env id update :branches #(into #{} (remove gone) %))))

(defn settle!
  "At the end of a session, waits until end, in milliseconds, for stopped agents to
  save their work, and tells where work is that nobody has merged. A hook or a
  signature can take longer. Then the worktree stays, and the next start names it."
  [{:keys [roster event!] :as env} end]
  (swap! roster vary-meta assoc ::closing true)
  (cancel! roster)
  (let [saves (vec (for [[id {:keys [state ended]}] @roster]
                     [id (if (= :asking state) (future (save-work! env id)) ended)]))]
    (doseq [[id save] saves
            :when (and save (= ::late (deref save (max 0 (- end (System/currentTimeMillis))) ::late)))]
      ;; The person left, so it must not go on by itself at the next start.
      (let [{:keys [place]} (change! env id #(cond-> % (running? %) (assoc :state :stopped)))]
        (event! {:type :notice :text (str "Agent " id " did not finish saving. Its work is in " (:dir place))}))))
  (try (tidy! env) (catch clojure.lang.ExceptionInfo _ nil))
  (doseq [[id {:keys [branches result] :as entry}] @roster
          :when (and result (not (running? entry)))
          :let [open (filter #(contains? branches (:branch %)) (cons result (:also result)))
                {:keys [worktree note]} result]
          :when (or (seq open) worktree note)]
    (event! {:type :notice :text (str "Agent " id " · not merged: " (worktree/summary {:also open :worktree worktree :note note}))})))

(defn resume!
  "Takes up the agents that an earlier process of this chat had. One that was at
  work when that process died goes on."
  [{:keys [roster ledger background] :as env}]
  (let [entries (ledger/entries ledger :agents)]
    (swap! roster #(merge entries %))
    (doseq [[id {:keys [collected? state] :as entry}] entries]
      (cond
        (running? entry) (start-turn! env id (str "Parensail ended while you worked, and your REPL is new. A step that was running may have had"
                                                  " its effect. Check that before you repeat it, then go on."))
        (not collected?) (do (when-not (= :asking state) (jobs/add! background (row entry)))
                             (tell! env id))))))

(defn heard!
  "Notes which agents the model has heard of, so that a restart does not tell it
  again. Call it when a save of the conversation includes what the model was told."
  [{:keys [roster background] :as env}]
  (let [open? (set (jobs/ready background))]
    (doseq [[id {:keys [told? collected?]}] @roster :when (and told? (not collected?) (not (open? id)))]
      (locking roster
        ;; It can have started another turn meanwhile.
        (when (:told? (get @roster id)) (change! env id assoc :collected? true))))))

;; Functions of the main agent

(defn- check-room [entries limit]
  (when (>= (count (filter running? (vals entries))) limit)
    (throw (ex-info (str limit " agents are running, which is the limit. Wait for one with (agent/await).") {}))))

(defn- forget-oldest! [{:keys [roster ledger]}]
  (doseq [{:keys [id]} (drop kept-limit (sort-by :started #(compare %2 %1) (remove #(or (running? %) (:place %)) (vals @roster))))]
    (swap! roster dissoc id)
    (ledger/remove! ledger :agents id)))

(defn- spawn! [{:keys [roster event! ledger model-now] :as env} {:strs [model task write effort requests] :as options}]
  (let [model (or model (when model-now (model-now)))
        rights (rights/wanted env options)
        write? (true? write)]
    (when-not (every? #(and (string? %) (not (str/blank? %))) [model task])
      (throw (ex-info "Supply a :task and a :model ID as text." {:argument true})))
    (when-not (or (nil? effort) (string? effort)) (throw (ex-info "Supply :effort as text." {:argument true})))
    (when-not (or (nil? requests) (pos-int? requests)) (throw (ex-info "Supply :requests as a positive number." {:argument true})))
    (locking roster
      (check-room @roster (:limit env))
      (let [id (subs (str (random-uuid)) 0 8)
            entry {:id id :model model :effort effort :task task :write? write? :rights rights :requests-limit (or requests default-requests)
                   :started (System/currentTimeMillis)}]
        (swap! roster assoc id
               (cond-> entry
                 ledger (assoc :transcript (with-log env nil (fn [store]
                                                               (log! entry (atom {:messages []}) store {:pending task})
                                                               (:id store))))))
        ;; A saved transcript has the task as its pending text.
        (start-turn! env id (when-not ledger task))
        (forget-oldest! env)
        (event! {:type :status :text (str "Agent started: " model)})
        id))))

(defn- send! [{:keys [roster] :as env} id text]
  (when-not (and (string? text) (not (str/blank? text))) (throw (ex-info "Supply the message as text." {:argument true})))
  (known env id)
  (locking roster
    (let [entry (known env id)]
      (if (running? entry)
        (do (change! env id update :inbox (fnil conj []) text) "Sent. The agent reads it after its current step.")
        (do (check-room @roster (:limit env))
            (start-turn! env id (str/join "\n\n" (remove nil? [(take-messages! env id) text])))
            "Sent. The agent goes on.")))))

(defn- first-at-rest!
  "Waits for the first of these agents that ended or has a question."
  [roster ids]
  (let [found (promise)
        look! (fn [entries] (when-let [id (some #(when-not (running? (get entries %)) %) ids)] (deliver found id)))
        watch (Object.)]
    (add-watch roster watch (fn [_ _ _ entries] (look! entries)))
    (try (look! @roster)
         @found
         (finally (remove-watch roster watch)))))

(defn- outcome [{:keys [state question report error write? result]}]
  (case state
    :asking {:question question}
    :finished (if write? (merge {:report report} result) {:report report})
    {:error (str (if (= :stopped state) "The agent was stopped." (str "The agent failed: " error))
                 (when (and write? result) (str " Its work: " (worktree/summary result) ".")))}))

(defn- collect!
  "Returns how a turn ended. Then that is no news any more."
  [{:keys [roster background] :as env} id]
  (locking roster
    (let [entry (change! env id assoc :collected? true)]
      (jobs/untell! background id)
      (outcome entry))))

(defn- await! [{:keys [roster event!] :as env} ids]
  (run! #(known env %) ids)
  (event! {:type :status :text (if (= 1 (count ids)) (str "Waiting for agent " (first ids)) "Waiting for an agent")})
  (let [{:keys [report error] :as result} (collect! env (first-at-rest! roster ids))]
    (cond error (throw (ex-info error {}))
          (= [:report] (keys result)) report
          :else result)))

(defn- await-any! [{:keys [roster event!] :as env} ids]
  (run! #(known env %) ids)
  ;; An agent whose result is known must not hide the others.
  (let [open (remove #(let [entry (get @roster %)] (and (:collected? entry) (not (running? entry)))) (or (seq ids) (keys @roster)))]
    (when (empty? open) (throw (ex-info "No agent is left to wait for. See (agent/list)." {})))
    (event! {:type :status :text "Waiting for an agent"})
    (let [id (first-at-rest! roster open)]
      (assoc (collect! env id) :id id))))

(defn- listed [{:keys [id model task write? state requests doing question]}]
  (cond-> {:id id :model model :task task :write (boolean write?) :state state :requests (or requests 0)}
    doing (assoc :doing doing)
    question (assoc :question question)))

(defn operations [{:keys [roster] :as settings}]
  (let [env (assoc settings :limit (limit settings))]
    {"agent/spawn"
     {:usage (str "(agent/spawn {:task \"...\"}) starts an agent that can only read, for research or an independent review; returns its id."
                  " {:write true} gives it a branch and a worktree from HEAD, for work that does not depend on yours."
                  " Options: :model id, :effort level, :requests n; and rights that you have yourself: :web true, :mcp [\"server\"],"
                  " :code true for code navigation, :host true for host commands. It sees only the task text, so include paths, constraints"
                  " and how to check the result. Do other work or finish your turn: you get its report, or its question, as soon as there is one.")
      :invoke (fn ([options] (spawn! env options))
                ([task options] (spawn! env (assoc options "task" task))))}
     "agent/await"
     {:usage (str "(agent/await id) waits for an agent and returns its report, or {:question ...}. (agent/await id id ...) returns the first that"
                  " ended or asks, with its :id; without IDs, the first of all. After {:write true} it returns :report, :branch, :commits and :files:"
                  " read the diff with git, then merge the branch. A merged branch is deleted after your reply."
                  " Commits on other branches are in :also. If Git refused a commit, :uncommitted tells why and :worktree has the files.")
      :invoke (fn [& ids] (if (= 1 (count ids)) (await! env ids) (await-any! env ids)))}
     "agent/send"
     {:usage (str "(agent/send id \"text\") answers the question of an agent, corrects one that runs, or gives more work to one that ended."
                  " It keeps its transcript.")
      :invoke (partial send! env)}
     "agent/read"
     {:usage (str "(agent/read id) the last messages of an agent's transcript, (agent/read id \"text\") search,"
                  " (agent/read id n [offset]) message n, continue at :next")
      :invoke (fn [id & [selection offset]] (transcript/select-text (vec (messages env (known env id))) selection offset))}
     "agent/list"
     {:usage "(agent/list) agents of this chat with :state and last action. (job/stop id) stops one"
      :invoke (fn [] (mapv listed (sort-by :started (vals @roster))))}}))
