(ns parensail.console
  "The interactive client. It runs in the live image: commands, completion and
  the conversation on screen. The core holds the session itself."
  (:require [clojure.string :as str]
            [parensail.attachment :as attachment]
            [parensail.builtins :as builtins]
            [parensail.client :as client]
            [parensail.commands :as commands]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.interaction :as interaction]
            [parensail.markdown :as markdown]
            [parensail.ribbon :as ribbon]
            [parensail.screen :as screen]
            [parensail.sessions :as sessions]
            [parensail.terminal :as term]
            [parensail.views :as views]
            [parensail.workbench :as workbench]))

(defonce ^{:doc "The running interface."} app (atom nil))

(defn registry
  "Every command of the running image by name, with commands that were added live.
  A namespace parensail.commands.SECTION.NAME that defines command adds /NAME."
  [direct?]
  (commands/registry
   (for [ns (all-ns)
         :let [[_ section id] (re-matches #"parensail\.commands\.([a-z]+)\.([a-z][a-z0-9-]*)" (str (ns-name ns)))
               command (when id (some-> (ns-resolve ns 'command) deref))]
         :when (map? command)]
     (assoc command :name (str "/" id) :section (str/capitalize section)))
   direct?))

(def ^:private restored-messages 16)

(defn- restore-message! [{:keys [screen] :as ui} index {:keys [role content] :as message}]
  (when-not (str/blank? content)
    (if (= role "user")
      ;; A prompt can hold a whole pasted log. An answer is always shown in full:
      ;; what it asks for or proposes comes last.
      (let [{:keys [source truncated?]} (markdown/preview content)]
        (when (seq source) (screen/append! screen :user source))
        (when truncated? (term/note! ui (str "… /recall #" index))))
      (do (screen/append! screen :reply content)
          (reset! (:reply screen) content))))
  (term/images! ui message))

(defn- restore-screen! [ui messages]
  ;; Never play back effects, system instructions, tool arguments or hidden
  ;; reasoning. The rest of the journal stays available via /recall.
  (let [messages (vec messages)
        spoken? (fn [{:keys [role content images skipped?]}]
                  (and (not skipped?) (#{"user" "assistant"} role) (or (seq images) (not (str/blank? content)))))
        start (or (last (take restored-messages (filter #(spoken? (nth messages %)) (range (dec (count messages)) -1 -1)))) 0)]
    (doseq [i (range start (count messages))
            :let [{:keys [role tool_calls skipped?] :as message} (nth messages i)]]
      (when (spoken? message) (restore-message! ui (inc i) message))
      (when (and (= "assistant" role) (not skipped?))
        (doseq [{:keys [result] :as cell} (history/round-cells tool_calls (take-while #(= "tool" (:role %)) (subvec messages (inc i))))]
          (term/work! ui :step (views/step (assoc (update cell :title #(or % "REPL")) :stopped? (boolean (re-find #"\A(?:Interrupted|Not run)\." result))))))))))

(defn- resume-info [ui {:keys [id state]}]
  (let [{:keys [messages pending interrupted?]} @state
        latest (rseq messages)
        request (when interrupted? (or pending (some #(when (= "user" (:role %)) (:content %)) latest)))]
    (restore-screen! ui messages)
    (term/note! ui (str "Resumed " (subs id 0 8) " · fresh REPL" (when interrupted? " · interrupted")))
    (when request (term/trace! ui "  Unfinished  " request))))

(defn- load-session!
  "Resets what belongs to the previous conversation."
  [{:keys [ui cells receipt]} {:keys [messages pending state]}]
  (reset! client/attachments
          (attachment/labelled (cond-> messages
                                 pending (conj {:role "user" :content pending :images (:pending-images @state)}))))
  (editor/restore-prompts! (:input ui) messages pending)
  (reset! cells (history/recent-cells messages))
  (reset! receipt {})
  (reset! (:inspector ui) nil))

(defn- change-directory! [{:keys [ui bench cells receipt]} path]
  (if-let [workspace (client/move! path)]
    (do (reset! receipt {})
        (reset! cells (history/recent-cells (:messages @client/current)))
        (reset! (:inspector ui) nil)
        ((:workspace! bench))
        (term/note! ui (str "Workspace: " (ribbon/path workspace) " · fresh REPL")))
    (term/message! ui "Already in this workspace.")))

(defn- resume! [{:keys [ui] :as app} selector]
  (let [{:keys [id state settings]} @client/current
        fork? (= :fork selector)]
    (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
    (let [matches (when (string? selector) (client/find-chat selector))
          target (:id (first matches))]
      (cond
        (and fork? (not (or (:pending @state) (seq (:messages @state))))) (term/note! ui "Nothing to fork yet.")
        (and (string? selector) (not target)) (term/note! ui "No saved session matches that ID or title.")
        (next matches) (do (term/note! ui "Multiple matches. Select one with the arrow keys or use a longer filter.")
                           (term/message! ui (sessions/listing (take 20 matches))))
        (= id target) (term/message! ui "Already in this session.")
        :else
        (let [{:keys [from id]} (client/switch! (if fork? :fork target))
              session @client/current]
          (screen/clear! (:screen ui))
          (load-session! app session)
          (cond
            fork? (term/note! ui (str "Forked " (subs from 0 8) " → " (subs id 0 8) " · fresh REPL"))
            target (resume-info ui session)
            :else (term/message! ui "New session.")))))))

(defn- dispatch! [{:keys [ui direct?] :as app} cmd arg]
  (let [session @client/current
        inspecting @(:inspection app)]
    (commands/dispatch!
     (assoc app :session session :settings (:settings session) :registry (registry direct?)
            :busy? (or (interaction/busy? app) (and inspecting (not (future-done? inspecting))))
            :say #(term/message! ui %) :switch! #(resume! app %)
            :change-directory! #(change-directory! app %)
            :inspect! #(interaction/inspect! app %)
            :start! #(interaction/enqueue! app cmd :command %))
     cmd arg)))

(defn shortcut!
  "Handles one named key action. Returns true, or text for an empty draft."
  [action]
  (when-let [{:keys [ui cells direct?] :as app} @app]
    (let [screen (:screen ui)
          nav (case action :up :back :down :forward action)]
      (cond
        @(:draft screen) (screen/shortcut! ui action)
        (and (or (not direct?) (#{:back :forward} nav)) (term/inspect! ui @cells nav)) true
        (screen/shortcut! ui action) true
        (= action :escape) (let [unsent (interaction/dequeue! app)]
                             (interaction/stop! app)
                             unsent)
        (not direct?)
        (case action
          :chat? true
          :trace (dispatch! app "/trace" :cycle)
          :dequeue (when-let [label (interaction/dequeue! app)] (term/refresh! ui) label)
          :effort (dispatch! app "/effort" :cycle)
          nil)))))

(defn submit!
  "Runs one submitted line. Returns :exit or :reload to leave."
  [{:keys [ui direct?] :as app} input]
  (let [[cmd arg] (when (and (string? input) (not (and direct? (commands/form? input)))) (commands/parse input))]
    (when (and (string? input) (not (str/blank? input))
               (not (and cmd arg (:echo-on-run? ((registry direct?) cmd)))))
      (term/echo! ui input))
    (cond
      (nil? input) :exit
      (= input ::term/interrupt) (interaction/stop! app)
      (str/blank? input) nil
      cmd (dispatch! app cmd arg)
      direct? (interaction/enqueue! app "REPL" :command #(term/message! ui (client/evaluate! input)))
      :else (interaction/enqueue! app input :steer #(client/prompt! input)))))

(defn- lazy-options [load!]
  (let [options (delay
                  (let [result (promise)
                        show #(when-let [{:keys [ui]} @app] (% ui))]
                    (future
                      (try (deliver result (vec (load!)))
                           (catch clojure.lang.ExceptionInfo e
                             (deliver result [])
                             (show #(term/error! % (ex-message e)))))
                      (show term/refresh!))
                    result))]
    #(deref (force options) 0 [])))

(defn- directory-picker []
  (let [active (volatile! nil)]
    (fn [prefix]
      (when-not (= prefix (:prefix @active))
        (vreset! active {:prefix prefix :load (lazy-options #(client/directories prefix))}))
      ((:load @active)))))

(defn suggestions [line]
  (when-let [{:keys [direct? bench recent files directories]} @app]
    (let [{:keys [state skills rules web-results]} @client/current]
      (commands/completions
       (registry direct?) line
       {:skills skills :rules rules :sources @web-results
        :recent #(@recent) :directories #(@directories %)
        :files (when-not direct? #(@files)) :models (:models bench) :model (:model @state)
        :model-details (fn [id]
                         (str (when (= id (:model @state)) "current  ")
                              (when-let [window ((:window bench) id)] (str (ribbon/tokens window) " context"))))}))))

(defn- refresh-files! [{:keys [files]}]
  (reset! files (lazy-options client/candidates)))

(defn- refresh-options!
  "One snapshot per editable line, never a directory read on redraw."
  [{:keys [recent directories] :as app}]
  (reset! recent (lazy-options client/chats))
  (reset! directories (directory-picker))
  (refresh-files! app))

;; Messages from the core

(defn event! [event]
  (when-let [{:keys [bench] :as app} @app]
    (case (:type event)
      (:edit :exit) (do (refresh-files! app) ((:workspace! bench)))
      ;; A cell can switch branches without a project command.
      :result ((:workspace! bench))
      :status (when (= "Thinking" (:text event)) ((:discover! bench)))
      nil)
    (if (= :job-ready (:type event))
      (do (refresh-files! app)
          ((:workspace! bench))
          (if (:wake? event)
            (interaction/enqueue! app (str "Job " (:id event)) :background #(client/wake! (:id event)))
            (term/note! (:ui app) (:text event))))
      (interaction/handle-event! app event))))

(defn input! [text] (when-let [{:keys [ui]} @app] (term/input! ui text)))
(defn size! [{:keys [cols rows]}] (when-let [{:keys [ui]} @app] (term/resize! ui cols rows)))
(defn colors! [colors] (when-let [{:keys [ui]} @app] (term/recolor! ui colors)))
(defn paused! [on?] (when-let [app @app] (interaction/pause! app on?)))
(defn changed! [] (when-let [{:keys [ui]} @app] (term/refresh! ui)))
(defn steer! []
  (when-let [prompt (some-> @app interaction/steer!)]
    (if (str/includes? (if (string? prompt) prompt (:content prompt)) "@")
      (client/call! :attach-files prompt)
      prompt)))

(defn redefined!
  "Applies a new definition to what already runs: the keys and the screen."
  []
  (when-let [{:keys [ui]} @app]
    (term/rebind! ui)
    (term/refresh! ui)))

(defn alive?
  "Draws one frame. Blocks while the editor is stuck, so the core can tell."
  []
  (changed!)
  true)

(defn- read-loop [{:keys [ui] :as app}]
  (loop []
    (refresh-options! app)
    (let [outcome (try (submit! app (term/prompt! ui))
                       (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))]
      (if (#{:exit :reload} outcome)
        ;; The core can refuse, for example a reload without a saved chat.
        (when-let [problem (try (client/call! :finish outcome) nil
                                (catch clojure.lang.ExceptionInfo e (ex-message e)))]
          (term/error! ui problem)
          (recur))
        (recur)))))

(defn start!
  "Opens the interface and returns. The session must already be in client/current."
  [{:keys [action inline? mouse? colors draft attachments note again? resume] :as options}]
  (let [direct? (= :repl action)
        terminal (term/virtual 80 24)
        bench (workbench/open {:session client/current :direct? direct? :refresh! #(changed!)
                               :status #(client/git-status %) :catalog #(client/catalog)})
        ui (term/open terminal #(suggestions %) #(shortcut! %) (:view bench)
                      {:inline? inline? :mouse? mouse? :colors colors
                       :paint! #(client/tell! :frame %) :print! #(client/tell! :print %)
                       :copy! #(client/copy! %) :repaint! #(client/tell! :repaint)
                       :defect! (fn [^Throwable e] (client/tell! :defect (str (.getSimpleName (class e)) ": " (ex-message e))))})
        opened (assoc (interaction/begin ui options) :bench bench :direct? direct?
                      :recent (atom nil) :files (atom nil) :directories (atom nil))
        session @client/current]
    (reset! app opened)
    (load-session! opened session)
    (swap! client/attachments merge attachments)
    ((:workspace! bench))
    (when (and (or resume again?) (not direct?) (seq (:messages session)))
      ((:discover! bench))
      ;; After a restart of this process the session, with its REPL, continues.
      (if again? (restore-screen! ui (:messages session)) (resume-info ui session)))
    (when-let [problem (:problem (:live session))] (term/error! ui problem))
    (when-let [skipped (seq (:skipped (:live session)))]
      (term/note! ui (str "Saved live changes skipped, because the release changed below them: " (str/join ", " skipped))))
    (when note (term/note! ui note))
    (when (seq draft) (.write (.getBuffer (:input ui)) ^String draft))
    (doto (Thread. ^Runnable #(read-loop opened) "console") .start)
    nil))

;; The registry finds commands among loaded namespaces.
(assert (seq builtins/all))
