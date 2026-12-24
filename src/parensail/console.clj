(ns parensail.console
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.markdown :as markdown]
            [parensail.interaction :as interaction]
            [parensail.live :as live]
            [parensail.project :as project]
            [parensail.ribbon :as ribbon]
            [parensail.screen :as screen]
            [parensail.session :as session]
            [parensail.sessions :as sessions]
            [parensail.terminal :as term]
            [parensail.workbench :as workbench]
            [parensail.workspace :as workspace]))

(defn- restore-screen! [screen messages]
  ;; Never play back effects, system instructions, tool arguments or hidden
  ;; reasoning. The rest of the journal stays available via /recall.
  (let [visible (keep-indexed (fn [i {:keys [role content skipped?]}]
                                (when (and (not skipped?) (#{"user" "assistant"} role) (not (str/blank? content)))
                                  [(- (count messages) i) role content]))
                              (rseq messages))]
    (doseq [[index role text] (reverse (take 16 visible))]
      (let [user? (= role "user")
            {:keys [source truncated?]} (markdown/preview text)]
        (when (seq source) (screen/append! screen (if user? :user :reply) source))
        (when truncated? (screen/append! screen :styled (str "  … /recall #" index)))
        (when-not user? (reset! (:reply screen) text))))))

(defn- resume-info [ui {:keys [state id]}]
  (let [{:keys [messages pending interrupted? model]} @state
        latest (rseq messages)
        request (when interrupted? (or pending (some #(when (= "user" (:role %)) (:content %)) latest)))
        answer (peek messages)]
    (when-let [screen (:screen ui)] (restore-screen! screen messages))
    (term/note! ui (str "Resumed " (subs id 0 8) " · " model " · fresh REPL"
                        (when interrupted? " · interrupted")))
    (when request (term/trace! ui "  Unfinished  " request))
    (when (and (not (:screen ui)) (not pending) (= "assistant" (:role answer)) (not (seq (:tool_calls answer))))
      (let [{:keys [source truncated?]} (markdown/preview (:content answer))]
        (term/answer! ui source)
        (when truncated? (term/note! ui (str "  Full reply  /recall #" (count messages))))))))

(defn- activate! [{:keys [ui current cells receipt]} options]
  ;; Validate and open the replacement before releasing the active session.
  (let [session (session/open-session options)
        [old] (reset-vals! current session)]
    (editor/restore-prompts! (:input ui) (:messages session) (:pending session))
    (reset! cells (history/recent-cells (:messages session)))
    (reset! receipt {})
    (reset! (:inspector ui) nil)
    (when-let [screen (:screen ui)] (screen/clear! screen))
    ((:close! old))
    session))

(defn- change-directory! [{:keys [ui bench current receipt cells]} options]
  ;; The conversation and its journal lock stay put. Only the execution
  ;; context is replaced. A failed open leaves the old one usable.
  (let [next-session (session/move! @current options)]
    (reset! current next-session)
    (reset! receipt {})
    (reset! cells (history/recent-cells (:messages next-session)))
    (reset! (:inspector ui) nil)
    ((:workspace! bench))
    (term/note! ui (str "Workspace: " (ribbon/path (:workspace options)) " · fresh REPL"))))

(defn- resume! [{:keys [ui current settings] :as app} selector]
  (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
  (let [old @current
        fork? (= :fork selector)
        ;; Re-resolve at submit time. Another session can have appeared while
        ;; the picker was open, even under a different working directory.
        matches (when (string? selector)
                  (if (re-matches #"(?i)[0-9a-f]{8}[0-9a-f-]*" selector)
                    [(history/locate settings selector)]
                    (sessions/matching (history/all-recent settings) selector)))
        target (:id (first matches))]
    (cond
      (and fork? (not (or (:pending @(:state old)) (seq (:messages @(:state old))))))
      (term/note! ui "Nothing to fork yet.")
      (and (string? selector) (not target)) (term/note! ui "No saved session matches that ID or title.")
      (next matches) (do (term/note! ui "Multiple matches. Select one with the arrow keys or use a longer filter.")
                         (term/message! ui (sessions/listing (take 20 matches))))
      (= (:id old) target) (term/message! ui "Already in this session.")
      :else
      (let [options (cond-> (assoc (dissoc settings :fork :source) :resume target)
                      fork? (assoc :fork (:id old) :source ((:fork-snapshot old))))
            next-session (activate! app options)]
        (cond
          fork? (term/note! ui (str "Forked " (subs (:id old) 0 8) " → " (subs (:id next-session) 0 8) " · fresh REPL"))
          target (resume-info ui next-session)
          :else (term/message! ui "New session."))))))

(defn- commands-for [registry session]
  (if-let [image (:live session)] (merge registry (live/commands image)) registry))

(defn- dispatch! [{:keys [current ui registry] :as app} cmd arg]
  (let [app (assoc app :session @current :settings (:settings @current)
                   :registry (commands-for registry @current))
        inspecting @(:inspection app)]
    (commands/dispatch!
     (assoc app :busy? (or (interaction/busy? app) (and inspecting (not (future-done? inspecting))))
            :say (partial term/message! ui) :switch! (partial resume! app)
            :change-directory! (partial change-directory! app)
            :inspect! (partial interaction/inspect! app)
            :start! (partial interaction/enqueue! app cmd :command))
     cmd arg)))

(defn- shortcut! [client action]
  (when-let [{:keys [ui cells direct?] :as app} @client]
    (let [screen (:screen ui)
          nav (case action :up :back :down :forward action)]
      (cond
        (and screen @(:draft screen)) (screen/shortcut! ui action)
        (and (or (not direct?) (#{:back :forward} nav)) (term/inspect! ui @cells nav)) true
        (and screen (screen/shortcut! ui action)) true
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

(defn- submit! [{:keys [ui current direct? pending registry] :as app} input]
  (let [session @current
        [cmd arg] (when (string? input) (commands/parse input))]
    (when (and (string? input) (not (str/blank? input))
               (not (and cmd arg (:echo-on-run? (registry cmd)))))
      (term/echo! ui input))
    (cond
      (= input ::term/closed) :closed
      (nil? input) :exit
      (= input ::term/interrupt) (interaction/stop! app)
      (str/blank? input) nil
      cmd (dispatch! app cmd arg)
      direct? (interaction/enqueue! app "REPL" :command #(term/message! ui (session/evaluate! session input)))
      (and @pending (re-matches #"(?i)y(es)?|no?" (str/trim input)))
      (term/message! ui "Use /allow or /deny with the request ID.")
      :else (interaction/enqueue! app input :steer #((:prompt! session) input)))))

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

(defn- directory-picker [settings client]
  (let [base (or (:scratch-origin settings) (:workspace settings))
        active (volatile! nil)]
    (fn [prefix]
      (when-not (= prefix (:prefix @active))
        (vreset! active {:prefix prefix :load (lazy-options #(workspace/directories base prefix) client)}))
      ((:load @active)))))

(defn- suggestions [registry pending current bench recent files directories]
  (fn [line]
    (let [{:keys [state skills web-results]} @current]
      (commands/completions
       (commands-for registry @current) line
       {:pending (:token @pending) :skills skills :sources @web-results
        :recent #(@recent) :directories #(@directories %)
        :files (when files #(@files)) :models (:models bench)
        :model-details (fn [id]
                         (str (when (= id (:model @state)) "current  ")
                              (when-let [window ((:window bench) id)] (str (ribbon/tokens window) " context"))))}))))

(defn- resume-line [{:keys [id state store settings]}]
  (when (and store (or (:pending @state) (seq (:messages @state))))
    (let [dir (:workspace settings)]
      (str "parensail "
           (when (and (or (:switched? settings) (:directory settings)) (not (re-find #"[\p{C}]" dir)))
             (str "-C '" (str/replace dir "'" "'\\''") "' "))
           "--resume " (subs id 0 8)))))

(defn run [settings registry]
  (let [pending (atom nil)
        direct? (= :repl (:action settings))
        current (atom nil)
        shortcuts (atom nil)
        bench (workbench/open settings current #(when-let [ui (:ui @shortcuts)] (term/refresh! ui)))
        recent (atom nil)
        files (atom nil)
        directories (atom nil)
        refresh-files! #(let [root (:workspace (:settings @current))]
                          (reset! files (lazy-options (fn [] (project/candidates root)) shortcuts)))
        suggest (suggestions registry pending current bench recent (when-not direct? files) directories)
        result (with-open [ui (term/connect suggest #(interaction/decide! pending nil %) (partial shortcut! shortcuts)
                                            (:view bench) (:inline settings) (:mouse settings))]
                 (let [client (interaction/begin ui pending settings)
                       emit! (:event! client)
                       settings (merge settings (select-keys client [:approve :steer!])
                                       {:interactive? true :model-window (:window bench) :registry registry
                                        :event! (fn [event]
                                                  (case (:type event)
                                                    (:edit :exit) (do (refresh-files!) ((:workspace! bench)))
                                                    :status (when (= "Thinking" (:text event)) ((:discover! bench)))
                                                    nil)
                                                  (emit! event))})
                       app (assoc client :current current :bench bench :registry registry :direct? direct?)]
                   (try
                     (let [session (session/open-session settings)]
                       (reset! current session)
                       (reset! shortcuts app)
                       ((:workspace! bench))
                       (when (and (not direct?) (:resume settings)) ((:discover! bench)))
                       (when (:resume settings)
                         (editor/restore-prompts! (:input ui) (:messages session) (:pending session))
                         (reset! (:cells app) (history/recent-cells (:messages session)))
                         (resume-info ui session))
                       (when-let [error (:error (live/status (:live session)))] (term/error! ui error)))
                     (loop []
            ;; One snapshot per editable line, never a directory read on redraw.
                       (let [active (:settings @current)]
                         (reset! recent (lazy-options #(when (:save? active) (vec (history/all-recent active))) shortcuts))
                         (reset! directories (directory-picker active shortcuts)))
                       (refresh-files!)
                       (let [input (term/prompt! ui)
                             outcome (try (submit! app input)
                                          (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))]
                         (case outcome
                           :exit (when (:screen ui) (resume-line @current))
                           :reload :reload
                           :closed nil
                           (recur))))
                     (finally
                       (reset! shortcuts nil)
                       ((:close! bench))
                       (interaction/close! client)
                       (when-let [session @current] ((:close! session)))))))]
    (if (= result :reload) result (when result (println result)))))
