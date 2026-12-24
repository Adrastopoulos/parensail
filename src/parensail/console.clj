(ns parensail.console
  (:require [clojure.string :as str]
            [parensail.activity :as activity]
            [parensail.commands :as commands]
            [parensail.context :as context]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.markdown :as markdown]
            [parensail.project :as project]
            [parensail.interaction :as interaction]
            [parensail.permissions :as permissions]
            [parensail.provider :as provider]
            [parensail.recall :as recall]
            [parensail.session :as session]
            [parensail.terminal :as term]))

(defn- show-policy [{:keys [policy paths settings]}]
  (let [{:keys [mode grants commands]} @policy
        tools (:executables settings)]
    (str "Mode: " (name mode) " · host grants: " (+ (count grants) (count commands))
         (when (seq tools) (str "\nExecutables: " (str/join ", " tools)))
         (when (seq @paths) (str "\nRead-only: " (str/join ", " @paths))))))

(defn- show-jobs [jobs]
  (if (empty? @jobs)
    "No reviewers."
    (str/join "\n" (for [[id {:keys [model task job]}] @jobs]
                     (str (subs id 0 8) "  " (if (realized? job) "done" "running") "  " model "  " task)))))

(defn- work [meter]
  (let [{:keys [provider tool approval requests cells] :or {provider 0 tool 0 approval 0 cells 0 requests 0}}
        (activity/snapshot meter)]
    (when (pos? requests)
      (str "\nWork: " (term/duration (+ provider tool))
           " · model " (term/duration provider) " (" requests (if (= requests 1) " call)" " calls)")
           " · tools " (term/duration tool) " (" cells (if (= cells 1) " cell)" " cells)")
           (when (pos? approval) (str "\nWaiting for approval: " (term/duration approval)))))))

(defn- summary [{:keys [id state store] :as session} active?]
  (let [{:keys [model effort interrupted? messages pending]} @state
        turns (+ (if pending 1 0) (count (filter #(= "user" (:role %)) messages)))]
    (str (when model (str "Model: " model (when effort (str " · " effort)) "\n"))
         "Session: " (if store (subs id 0 8) "not saved") " · " turns (if (= turns 1) " turn" " turns")
         (cond active? " · active" interrupted? " · unfinished") (work (:meter session))
         "\n" (show-policy session))))

(defn- token-summary [counts]
  (str/join " · " (for [[key label] [[:input "input"] [:output "output"]
                                     [:cache-read "cache read"] [:cache-write "cache write"]]
                        :let [n (counts key)] :when n]
                    (str n " " label))))

(defn- context [{:keys [sources skills settings state meter]}]
  (let [{:keys [messages usage projection]} @state
        {:keys [reports requests] :as totals} (activity/snapshot meter)]
    (str (count messages) " messages · " (count (filter :tool_call_id messages)) " tool results"
         (when usage (str "\nLast request (tokens): " (token-summary usage)))
         (when reports (str "\nReported tokens (" reports "/" requests " calls): " (token-summary totals)))
         "\nTool history: " (when projection (str (:kept-tool-chars projection) " / "))
         (or (:tool-history-chars settings) context/default-tool-budget) " characters"
         (when projection (str " · " (:kept-rounds projection) " rounds kept · " (:omitted-rounds projection) " omitted"))
         "\nAnswers: " (if projection (str (:kept-answer-chars projection) " characters kept · "
                                           (:omitted-answers projection) " omitted · ") "")
         (or (:answer-history-chars settings) context/default-answer-budget) " plus latest"
         "\nInstructions: " (if (seq sources) (str/join ", " sources) "none")
         "\nSkills: " (if (seq skills) (str/join ", " (keys skills)) "none"))))

(defn- resume-info [ui {:keys [state id]}]
  (let [{:keys [messages pending interrupted? model]} @state
        latest (rseq messages)
        request (when interrupted? (or pending (some #(when (= "user" (:role %)) (:content %)) latest)))
        answer (peek messages)]
    (term/note! ui (str "Resumed " (subs id 0 8) " · " model " · fresh REPL"
                        (when interrupted? " · interrupted")))
    (when request (term/trace! ui "  Unfinished  " request))
    (when (and (not pending) (= "assistant" (:role answer)) (not (seq (:tool_calls answer))))
      (let [{:keys [source truncated?]} (markdown/preview (:content answer))]
        (term/answer! ui source)
        (when truncated? (term/note! ui (str "  Full reply  /recall #" (count messages))))))))

(defn- resume! [{:keys [ui current settings cells]} selector]
  (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
  (let [old @current
        fork? (= :fork selector)
        ;; The picker is a preview. Recheck the submitted selector, including
        ;; ambiguous prefixes of the current session, against the workspace.
        matches (when (string? selector) (commands/matching-sessions (history/recent settings) selector))
        target (:id (first matches))]
    (cond
      (and fork? (not (or (:pending @(:state old)) (seq (:messages @(:state old))))))
      (term/note! ui "Nothing to fork yet.")
      (and (string? selector) (not target)) (term/note! ui "No matching session in this workspace.")
      (next matches) (do (term/note! ui "Multiple matches. Select one with the arrow keys or use a longer filter.")
                         (term/message! ui (commands/sessions (take 20 matches))))
      (= (:id old) target) (term/message! ui "Already in this session.")
      :else
      (let [options (cond-> (assoc settings :resume target)
                      fork? (assoc :fork (:id old) :source ((:fork-snapshot old))))
            next-session (session/open-session options)]
        (reset! current next-session)
        (editor/restore-prompts! (:input ui) (:messages next-session) (:pending next-session))
        (reset! cells (history/recent-cells (:messages next-session)))
        ((:close! old))
        (cond
          fork? (term/note! ui (str "Forked " (subs (:id old) 0 8) " → " (subs (:id next-session) 0 8) " · fresh REPL"))
          target (resume-info ui next-session)
          :else (term/message! ui "New session."))))))

(defn- permission! [{:keys [pending ui]} command arg]
  (let [[id scope & extra] (when arg (str/split arg #"\s+"))
        allow? (= command "/allow")]
    (when-not (and id (not extra) (or (nil? scope) (and allow? (= scope "session")))
                   (interaction/decide! pending id (if scope :session allow?)))
      (term/message! ui "No matching request."))))

(defn- reload! [{:keys [store state id]}]
  (let [file (System/getProperty "parensail.restart")]
    (when-not (and file store (or (:pending @state) (seq (:messages @state))))
      (throw (ex-info "Reload requires a saved conversation and the parensail launcher." {})))
    (spit file id)
    :reload))

(defn- recent-cells! [{:keys [ui cells]} arg]
  (let [n (if arg (parse-long arg) 1)]
    (cond
      (not (and n (<= 1 n 20))) (term/message! ui "Usage: /last [1–20]")
      (empty? @cells) (term/note! ui "No cells yet.")
      :else (doseq [{:keys [code result]} (take-last n @cells)]
              (term/message! ui (str "  clj  " code "\n    →  " result))))))

(defn- trace! [{:keys [ui trace]} mode]
  (when mode
    (when-not (#{"quiet" "compact" "full"} mode) (throw (ex-info (commands/help false "trace") {})))
    (reset! trace mode))
  (term/note! ui (str "Trace: " @trace)))

(defn- shortcut! [client action]
  (when-let [{:keys [trace] :as app} @client]
    (case action
      :last (recent-cells! app nil)
      :trace (trace! app ({"quiet" "compact" "compact" "full" "full" "quiet"} @trace)))))

(defn- diff! [ui workspace path]
  (let [{:keys [patch untracked]} (project/diff workspace path)]
    (when (and (str/blank? patch) (empty? untracked)) (term/note! ui "No changes."))
    (when (seq patch) (term/diff! ui patch))
    (doseq [file (take 30 untracked)] (term/trace! ui "  new  " file "32"))
    (when (> (count untracked) 30) (term/note! ui (str "  … " (- (count untracked) 30) " more")))))

(defn- recall! [ui messages arg]
  (let [[_ number query] (re-matches #"(?s)#([0-9]+)(?:\s+(.+))?" arg)]
    (if (and number (not query))
      (let [{:keys [index role content]} (recall/read-message messages (parse-long number))]
        (term/note! ui (str "#" index "  " role))
        (if (= role "assistant") (term/answer! ui content) (term/message! ui content)))
      (let [opts (if number {:before (parse-long number)} {})
            hits (recall/search messages (or query arg) opts)]
        (if (seq hits)
          (doseq [{:keys [index role excerpt]} hits]
            (term/prose! ui (str "#" index "  " role "  " excerpt)))
          (term/note! ui "No matches in this conversation."))
        (when (= 10 (count hits))
          (term/note! ui (str "  Search earlier  /recall #" (:index (peek hits)) " TEXT")))))))

(defn- live-command! [{:keys [ui settings current trace pending] :as app} cmd arg]
  (let [{:keys [skills operations state policy jobs] :as session} @current
        direct? (= :repl (:action settings))
        say #(term/message! ui %)]
    (case cmd
      "/stop" (interaction/stop! app)
      "/help" (term/prose! ui (commands/help direct? arg))
      "/status" (do (term/prose! ui (str (summary session (interaction/busy? app)) (when-not direct? (str "\nTrace: " @trace))))
                    (term/trace! ui "Workspace: " (:workspace settings)))
      "/tools" (say (str/join "\n" (cond-> (into ["(file/lines path first last) numbered lines, up to 100"
                                                  "(file/edit path old new) or (file/edit path [[old new] ...])"
                                                  "(file/write path text) replace or create a file"]
                                                 (map :usage) (vals operations))
                                     (:helpers @state) (conj (:helpers @state)))))
      ("/allow" "/deny") (permission! app cmd arg)
      "/permissions" (if arg
                       (do (permissions/change! policy (keyword arg))
                           (when-let [request @pending]
                             (when (= arg "auto")
                               (interaction/decide! pending (:token request) :skip)))
                           (say (show-policy session)))
                       (say (str (show-policy session)
                                 (apply str (map #(str "\n  " (pr-str %)) (concat (:commands @policy) (:grants @policy)))))))
      "/context" (term/prose! ui (context session))
      "/skills" (cond
                  (empty? skills) (say "No skills discovered.")
                  arg (term/answer! ui (str/replace-first ((get-in operations ["skill/load" :invoke]) arg)
                                                          #"(?s)\A---\r?\n.*?\r?\n---(?:\r?\n|$)" ""))
                  :else (say (str/join "\n" (map (fn [[id desc]] (str id "  " desc)) skills))))
      "/jobs" (say (show-jobs jobs))
      "/trace" (trace! app arg)
      "/last" (recent-cells! app arg)
      "/queue" (let [items (interaction/queue app)]
                 (if (empty? items) (say "Queue empty.")
                     (doseq [{:keys [label steer?]} items]
                       (term/trace! ui (if steer? "  Steer  " "  Next   ") label))))
      "/model" (say (:model @state))
      "/effort" (say (or (:effort @state) "default"))
      ("/sessions" "/resume") (say (if (:save? settings) (commands/sessions (take 20 (history/recent settings)))
                                       "Session history is disabled.")))))

(defn- submit! [{:keys [ui current settings model-list] :as app} input]
  (let [{:keys [state policy] :as session} @current
        {:keys [pending interrupted?]} @state
        direct? (= :repl (:action settings))
        [cmd arg] (when (string? input) (commands/parse input))
        say #(term/message! ui %)
        start #(interaction/enqueue! app input false %)
        task #(session/prompt! session % (:budget settings))
        busy? (interaction/busy? app)]
    (cond
      (or (nil? input) (= cmd "/exit")) :exit
      (= input ::term/interrupt) (when (or busy? (seq @(:jobs session))) (interaction/stop! app))
      (str/blank? input) nil
      (#{"/stop" "/help" "/status" "/tools" "/permissions" "/allow" "/deny"} cmd) (live-command! app cmd arg)
      (and (not direct?) (or (#{"/jobs" "/context" "/skills" "/trace" "/last" "/sessions"} cmd)
                             (and (nil? arg) (#{"/model" "/effort" "/resume" "/queue"} cmd))))
      (live-command! app cmd arg)
      (or (and direct? (not cmd)) (and (not direct?) (= cmd "/repl")))
      (if (seq arg) (start #(say (session/evaluate! session arg))) (say "Usage: /repl FORM"))
      (and (not direct?) (not cmd))
      (if (and @(:pending app) (re-matches #"(?i)y(es)?|no?" (str/trim input)))
        (say "Use /allow or /deny with the request ID.")
        (interaction/enqueue! app input true #(task input)))
      (and (not direct?) (= cmd "/queue")) (interaction/enqueue! app arg false #(task arg))
      (and (not direct?) (= cmd "/recall"))
      (if arg (interaction/inspect! app #(recall! ui (:messages @state) arg))
          (say (commands/help false "recall")))
      (and (not direct?) (= cmd "/models"))
      (interaction/inspect! app #(say (str/join "\n" (model-list))))
      (and (not direct?) (= cmd "/diff"))
      (interaction/inspect! app #(diff! ui (:workspace settings) arg))
      (and (not direct?) (= cmd "/model"))
      (if (re-matches #"\S+" arg)
        (start #(do (session/set-model! session arg) (say (str "Model: " arg))))
        (say "Usage: /model ID"))
      (and (not direct?) (= cmd "/effort"))
      (if (re-matches #"[a-z][a-z0-9_-]*" arg)
        (start #(do (session/set-effort! session (when-not (= arg "default") arg)) (say (str "Effort: " arg))))
        (say "Usage: /effort LEVEL"))
      (and busy? (= cmd "/continue")) (say "Already running.")
      (and busy? (#{"/read" "/new" "/reload" "/resume" "/fork" "/persist"} cmd)) (say "Session busy.")
      (= cmd "/read") (if arg (say (str "Read-only: " (session/add-read! session arg) " · fresh REPL"))
                          (say "Usage: /read PATH"))
      direct? (say "Unknown REPL command.")
      (= cmd "/reload") (reload! session)
      (= cmd "/new") (resume! app nil)
      (= cmd "/fork") (if arg (say (commands/help false "fork")) (resume! app :fork))
      (= cmd "/resume") (resume! app arg)
      (= cmd "/continue") (if interrupted?
                            (start #(task (or pending "Continue the interrupted task. Check current state first.")))
                            (say "No interrupted turn."))
      (and (= cmd "/persist") (= :ask (:mode @policy))) (say "Unattended work requires workspace or auto mode.")
      (= cmd "/persist")
      (let [[limit goal] (when arg (str/split arg #"\s+" 2))]
        (if (str/blank? goal) (say "Usage: /persist 2h GOAL")
            (let [duration (commands/duration limit)]
              (start #(session/prompt! session goal duration)))))
      :else (say (str "Unknown command: " cmd)))))

(defn- lazy-options [load! client]
  (let [options (delay
                  (let [result (promise)]
                    (future
                      (try (deliver result (load!))
                           (catch clojure.lang.ExceptionInfo e
                             (deliver result [])
                             (when-let [ui (:ui @client)] (term/error! ui (ex-message e)))))
                      (when-let [ui (:ui @client)] (term/refresh! ui)))
                    result))]
    #(deref (force options) 0 [])))

(defn- suggestions [settings pending current models client recent files]
  (let [catalog (lazy-options models client)]
    (fn [line]
      (commands/completions
       (= :repl (:action settings)) line
       {:pending (:token @pending) :skills (:skills @current)
        :recent #(when (:save? settings) (force @recent))
        :files #(@files) :models catalog}))))

(defn run [settings]
  (let [pending (atom nil)
        direct? (= :repl (:action settings))
        models (memoize #(provider/models (:connection settings)))
        current (atom nil)
        shortcuts (atom nil)
        recent (atom nil)
        files (atom nil)
        refresh-files! #(reset! files (lazy-options (fn [] (project/candidates (:workspace settings))) shortcuts))
        suggest (suggestions settings pending current models shortcuts recent files)]
    (with-open [ui (term/open suggest #(interaction/decide! pending nil %) (partial shortcut! shortcuts))]
      (let [client (interaction/begin ui pending settings)
            emit! (:event! client)
            settings (merge settings (select-keys client [:approve :steer!])
                            {:interactive? true
                             :event! (fn [event]
                                       (when (= :edit (:type event)) (refresh-files!))
                                       (emit! event))})
            app (assoc client :settings settings :current current :model-list models)]
        (try
          (let [session (session/open-session settings)]
            (reset! current session)
            (when-not direct? (reset! shortcuts app))
            (term/intro! ui (:workspace settings) (:model @(:state session)) direct? (:mode @(:policy session)))
            (when (:resume settings)
              (editor/restore-prompts! (:input ui) (:messages session) (:pending session))
              (reset! (:cells app) (history/recent-cells (:messages session)))
              (resume-info ui session)))
          (loop []
            ;; One snapshot per editable line, never a directory read on redraw.
            (reset! recent (delay (vec (history/recent settings))))
            (refresh-files!)
            (let [input (term/prompt! ui)
                  outcome (try (submit! app input)
                               (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))]
              (case outcome
                :exit nil
                :reload :reload
                (recur))))
          (finally
            (reset! shortcuts nil)
            (interaction/close! client)
            (when-let [session @current] ((:close! session)))))))))
