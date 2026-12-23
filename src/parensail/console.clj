(ns parensail.console
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.history :as history]
            [parensail.interaction :as interaction]
            [parensail.permissions :as permissions]
            [parensail.provider :as provider]
            [parensail.session :as session]
            [parensail.terminal :as term]))

(defn- show-policy [{:keys [policy paths]}]
  (let [{:keys [mode grants commands]} @policy]
    (str "Mode: " (name mode) " · host grants: " (+ (count grants) (count commands))
         (when (seq @paths) (str "\nRead-only: " (str/join ", " @paths))))))

(defn- show-jobs [jobs]
  (if (empty? @jobs)
    "No reviewers."
    (str/join "\n" (for [[id {:keys [model task job]}] @jobs]
                     (str (subs id 0 8) "  " (if (realized? job) "done" "running") "  " model "  " task)))))

(defn- summary [{:keys [id state store settings] :as session}]
  (let [{:keys [model interrupted? messages pending]} @state
        turns (+ (if pending 1 0) (count (filter #(= "user" (:role %)) messages)))]
    (str (when model (str "Model: " model "\n")) "Workspace: " (:workspace settings)
         "\nSession: " (if store id "not saved") " · " turns (if (= turns 1) " turn" " turns")
         (when interrupted? " · unfinished") "\n" (show-policy session))))

(defn- resume-info [ui {:keys [state id]}]
  (let [{:keys [messages pending interrupted? model]} @state
        tail (or pending (some #(when (and (#{"user" "assistant"} (:role %))
                                           (not (str/blank? (:content %)))) (:content %))
                               (rseq messages)))]
    (term/message! ui (str "Resumed " (subs id 0 8) " · " model " · fresh REPL"
                           (when interrupted? "\nInterrupted. Use /continue to proceed.")
                           (when tail (str "\n" (subs tail 0 (min (count tail) 360))))))))

(defn- resume! [{:keys [ui current settings last-cell]} selector]
  (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
  (let [old @current]
    (if (and (string? selector) (str/starts-with? (:id old) selector))
      (term/message! ui "Already in this session.")
      (let [next-session (session/open-session (assoc settings :resume selector))]
        (reset! current next-session)
        (reset! last-cell nil)
        ((:close! old))
        (if selector (resume-info ui next-session) (term/message! ui "New session."))))))

(defn- permission! [{:keys [pending ui]} command arg]
  (let [[id scope & extra] (when arg (str/split arg #"\s+"))
        allow? (= command "/allow")]
    (when-not (and id (not extra) (or (nil? scope) (and allow? (= scope "session")))
                   (interaction/decide! pending id (if scope :session allow?)))
      (term/message! ui "No matching request. Use /allow ID [session] or /deny ID."))))

(defn- reload! [{:keys [store state id]}]
  (let [file (System/getProperty "parensail.restart")]
    (when-not (and file store (or (:pending @state) (seq (:messages @state))))
      (throw (ex-info "Reload requires a saved conversation and the parensail launcher." {})))
    (spit file id)
    :reload))

(defn- submit! [{:keys [ui current last-cell settings model-list] :as app} input]
  (let [{:keys [state jobs policy operations] :as session} @current
        {:keys [model helpers pending interrupted?]} @state
        direct? (= :repl (:action settings))
        [cmd arg] (when (string? input) (commands/parse input))
        say #(term/message! ui %)
        start #(interaction/enqueue! app %)
        busy? (interaction/busy? app)]
    (cond
      (= input ::term/interrupt) (when busy? (interaction/stop! app))
      (or (nil? input) (= cmd "/exit")) :exit
      (str/blank? input) nil
      (= cmd "/stop") (if busy? (interaction/stop! app) (say "Nothing running."))
      (= cmd "/help") (say (commands/help direct? arg))
      (= cmd "/status") (say (summary session))
      (= cmd "/tools") (say (if (or (seq operations) helpers)
                              (str/join "\n" (cond-> (mapv :usage (vals operations)) helpers (conj helpers)))
                              "No host functions enabled."))
      (#{"/allow" "/deny"} cmd) (permission! app cmd arg)
      (and (= cmd "/permissions") (not arg))
      (say (str (show-policy session)
                (apply str (map #(str "\n  " (pr-str %)) (concat (:commands @policy) (:grants @policy))))
                "\n/permissions workspace | auto | ask | reset"))
      (and (= cmd "/model") (not arg) (not direct?)) (say model)
      (and (= cmd "/jobs") (not direct?)) (say (show-jobs jobs))
      (and (not direct?) (= cmd "/models") (not busy?)) (start #(say (str/join "\n" (model-list))))
      (and (= cmd "/last") (not direct?))
      (say (if-let [{:keys [code result]} @last-cell] (str code "\n" result) "No cells yet."))
      (and (not direct?) (or (= cmd "/sessions") (and (= cmd "/resume") (not arg))))
      (say (if (:save? settings) (commands/sessions (take 20 (history/recent settings)))
               "Session history is disabled."))
      (and (not cmd) (not direct?))
      (if (and @(:pending app) (re-matches #"(?i)y(es)?|no?" (str/trim input)))
        (say "Use the request shortcut or /allow ID or /deny ID. No action taken.")
        (start #(session/prompt! session input (:budget settings))))
      (and (= cmd "/permissions") (= arg "auto"))
      (do (permissions/change! policy :auto)
          (when-let [request @(:pending app)]
            (interaction/decide! (:pending app) (:token request) :skip))
          (say (show-policy session)))
      busy? (say "A turn is active. Use /stop before changing the session.")
      (= cmd "/permissions") (do (permissions/change! policy (keyword arg)) (say (show-policy session)))
      (= cmd "/read") (if arg (say (str "Read-only: " (session/add-read! session arg) " · fresh REPL"))
                          (say "Usage: /read PATH"))
      (or (and direct? (not cmd)) (and (not direct?) (= cmd "/repl")))
      (if (seq arg) (start #(say (session/evaluate! session arg))) (say "Usage: /repl FORM"))
      direct? (say "Unknown REPL command. Use /help.")
      (= cmd "/reload") (reload! session)
      (= cmd "/new") (resume! app nil)
      (= cmd "/resume") (resume! app arg)
      (= cmd "/model") (if (re-matches #"\S+" arg)
                         (do (session/set-model! session arg) (say (str "Model: " arg)))
                         (say "Usage: /model ID"))
      (= cmd "/continue")
      (if interrupted?
        (start #(session/prompt! session (or pending "Continue the interrupted task. Check current state first.")
                                 (:budget settings)))
        (say "No interrupted turn."))
      (and (= cmd "/persist") (= :ask (:mode @policy)))
      (say "Switch to /permissions workspace or auto before starting unattended work.")
      (= cmd "/persist")
      (let [[limit goal] (when arg (str/split arg #"\s+" 2))]
        (if (str/blank? goal) (say "Usage: /persist 2h GOAL")
            (let [duration (commands/duration limit)]
              (start #(session/prompt! session goal duration)))))
      :else (say (str "Unknown command: " cmd ". Use /help.")))))

(defn- suggestions [settings pending models]
  (let [attempt (atom nil)]
    (fn [line]
      (commands/completions
       (= :repl (:action settings)) line
       {:pending (:token @pending)
        :recent #(take 20 (history/recent settings))
        ;; Completion must never block JLine on the network.
        :models #(do (when-not @attempt (reset! attempt (future (try (models)
                                                                     (catch clojure.lang.ExceptionInfo _ [])))))
                     (deref @attempt 0 []))}))))

(defn run [settings]
  (let [pending (atom nil)
        direct? (= :repl (:action settings))
        models (memoize #(provider/models (:connection settings)))
        suggest (suggestions settings pending models)]
    (with-open [ui (term/open suggest #(interaction/decide! pending nil %))]
      (let [client (interaction/begin ui pending (:verbose settings))
            current (atom nil)
            settings (merge settings (select-keys client [:event! :approve]) {:interactive? true})
            app (assoc client :settings settings :current current :model-list models)]
        (try
          (let [session (session/open-session settings)]
            (reset! current session)
            (term/intro! ui (:workspace settings) (:model @(:state session)) direct? (:mode @(:policy session)))
            (when (:resume settings) (resume-info ui session)))
          (loop []
            (let [input (term/prompt! ui)
                  outcome (try (submit! app input)
                               (catch clojure.lang.ExceptionInfo e (term/message! ui (ex-message e))))]
              (case outcome
                :exit nil
                :reload :reload
                (recur))))
          (finally
            (interaction/close! client)
            (when-let [session @current] ((:close! session)))))))))
