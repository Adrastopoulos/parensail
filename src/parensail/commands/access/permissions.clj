(ns parensail.commands.access.permissions
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.workspace.command-line :as command-line]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(defn- marked [rules place]
  (for [[kind rules] rules, rule rules] (str (name kind) "  " rule "  (" place ")")))

(defn- allowed-now [{:keys [rules alike]}]
  (for [allowed (concat rules alike)]
    (str "allow  " (cond (string? allowed) allowed
                         (:peer allowed) (str "messages to chat " (:peer allowed))
                         (:outside-sandbox allowed) (command-line/text (:outside-sandbox allowed))
                         :else (pr-str allowed))
         "  (this session)")))

(defn facts [{:keys [policy paths settings operations]}]
  (let [{:keys [mode rules saved session]} @policy
        tools (:executables settings)]
    (cond-> {:mode mode
             :rules (vec (concat (marked rules "settings") (marked saved "project") (allowed-now session)))}
      (contains? operations "policy/check") (assoc :command-policy true)
      (seq tools) (assoc :executables (vec tools))
      (seq @paths) (assoc :read-only (vec @paths)))))

(defn text [{:keys [mode rules command-policy executables read-only]}]
  (str "Mode: " (name mode) " · rules: " (count rules)
       (when command-policy " · command policy on")
       (when executables (str "\nExecutables: " (str/join ", " executables)))
       (when read-only (str "\nRead-only: " (str/join ", " read-only)))))

(def command
  {:repl? true :rest 1 :args "[workspace|full|auto|ask|reset|allow|deny|forget [RULE]]"
   :help "Show or change the mode and the rules, such as /permissions allow Bash(git push *). Full asks only to sign in, or where a rule says so"
   :suggest (fn [_ part] (commands/matching part [:workspace :full :auto :ask :reset :allow :deny :forget]))
   :run (fn ([{:keys [session]}] (facts session))
          ([_ mode]
           (client/call! :permit (keyword mode))
           (when (= mode "auto") (client/tell! :withdraw :skip))
           (facts @client/current))
          ([_ kind rule]
           (client/call! :change-rule (case kind "forget" nil ("allow" "ask" "deny") (keyword kind)
                                            (throw (ex-info "Use allow, ask, deny or forget with a rule, such as /permissions allow Bash(git push *)." {}))) rule)
           (facts @client/current)))
   :show (fn [{:keys [ui]} {:keys [rules] :as facts}]
           (term/message! ui (str/join "\n" (cons (text facts) (map #(str "  " (str/replace % #"\s*\n\s*" " ")) rules)))))})
