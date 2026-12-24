(ns parensail.console
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.editor :as editor]
            [parensail.history :as history]
            [parensail.markdown :as markdown]
            [parensail.interaction :as interaction]
            [parensail.project :as project]
            [parensail.ribbon :as ribbon]
            [parensail.session :as session]
            [parensail.sessions :as sessions]
            [parensail.terminal :as term]
            [parensail.workbench :as workbench]))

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

(defn- resume! [{:keys [ui current settings cells receipt]} selector]
  (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
  (let [old @current
        fork? (= :fork selector)
        ;; The picker is a preview. Recheck the submitted selector, including
        ;; ambiguous prefixes of the current session, against the workspace.
        matches (when (string? selector) (sessions/matching (history/recent settings) selector))
        target (:id (first matches))]
    (cond
      (and fork? (not (or (:pending @(:state old)) (seq (:messages @(:state old))))))
      (term/note! ui "Nothing to fork yet.")
      (and (string? selector) (not target)) (term/note! ui "No matching session in this workspace.")
      (next matches) (do (term/note! ui "Multiple matches. Select one with the arrow keys or use a longer filter.")
                         (term/message! ui (sessions/listing (take 20 matches))))
      (= (:id old) target) (term/message! ui "Already in this session.")
      :else
      (let [options (cond-> (assoc settings :resume target)
                      fork? (assoc :fork (:id old) :source ((:fork-snapshot old))))
            next-session (session/open-session options)]
        (reset! current next-session)
        (editor/restore-prompts! (:input ui) (:messages next-session) (:pending next-session))
        (reset! cells (history/recent-cells (:messages next-session)))
        (reset! receipt {})
        ((:close! old))
        (cond
          fork? (term/note! ui (str "Forked " (subs (:id old) 0 8) " → " (subs (:id next-session) 0 8) " · fresh REPL"))
          target (resume-info ui next-session)
          :else (term/message! ui "New session."))))))

(defn- dispatch! [{:keys [current ui] :as app} cmd arg]
  (commands/dispatch!
   (assoc app :session @current :busy? (interaction/busy? app)
          :say (partial term/message! ui) :switch! (partial resume! app)
          :inspect! (partial interaction/inspect! app)
          :start! (partial interaction/enqueue! app cmd :command))
   cmd arg))

(defn- shortcut! [client action]
  (when-let [{:keys [ui cells direct?] :as app} @client]
    (or (when (or (not direct?) (#{:back :forward} action))
          (term/inspect! ui @cells action))
        (when (= action :escape) (interaction/stop! app))
        (when-not direct?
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

(defn- suggestions [registry pending current bench recent files]
  (fn [line]
    (let [{:keys [state skills web-results]} @current]
      (commands/completions
       registry line
       {:pending (:token @pending) :skills skills :sources @web-results
        :recent #(force @recent)
        :files (when files #(@files)) :models (:models bench)
        :model-details (fn [id]
                         (str (when (= id (:model @state)) "current  ")
                              (when-let [window ((:window bench) id)] (str (ribbon/tokens window) " context"))))}))))

(defn run [settings registry]
  (let [pending (atom nil)
        direct? (= :repl (:action settings))
        current (atom nil)
        shortcuts (atom nil)
        bench (workbench/open settings current #(when-let [ui (:ui @shortcuts)] (term/refresh! ui)))
        recent (atom nil)
        files (atom nil)
        refresh-files! #(reset! files (lazy-options (fn [] (project/candidates (:workspace settings))) shortcuts))
        suggest (suggestions registry pending current bench recent (when-not direct? files))]
    (with-open [ui (term/open suggest #(interaction/decide! pending nil %) (partial shortcut! shortcuts) (:view bench))]
      (let [client (interaction/begin ui pending settings)
            emit! (:event! client)
            settings (merge settings (select-keys client [:approve :steer!])
                            {:interactive? true
                             :event! (fn [event]
                                       (case (:type event)
                                         (:edit :exit) (do (refresh-files!) ((:workspace! bench)))
                                         :status (when (= "Thinking" (:text event)) ((:discover! bench)))
                                         nil)
                                       (emit! event))})
            app (assoc client :settings settings :current current :bench bench :registry registry :direct? direct?)]
        (try
          (let [session (session/open-session settings)]
            (reset! current session)
            (reset! shortcuts app)
            ((:workspace! bench))
            (when (and (not direct?) (:resume settings)) ((:discover! bench)))
            (when (:resume settings)
              (editor/restore-prompts! (:input ui) (:messages session) (:pending session))
              (reset! (:cells app) (history/recent-cells (:messages session)))
              (resume-info ui session)))
          (loop []
            ;; One snapshot per editable line, never a directory read on redraw.
            (reset! recent (delay (when (:save? settings) (vec (history/recent settings)))))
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
            ((:close! bench))
            (interaction/close! client)
            (when-let [session @current] ((:close! session)))))))))
