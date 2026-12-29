(ns parensail.commands.access.permissions
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.workspace.command-line :as command-line]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(defn- line [{:keys [mcp tool prefix hook address outside-sandbox agents worktrees add-dir searches] :as grant}]
  (cond
    searches "web searches"
    agents "agents"
    worktrees "worktrees of this repository"
    add-dir add-dir
    mcp (str (name mcp) " · " (or tool "every tool"))
    prefix (str (str/join " " prefix) " …")
    hook (str hook " hook on the host")
    address (str address " · every page")
    outside-sandbox (command-line/text outside-sandbox)
    :else (pr-str grant)))

(defn- short-line [grant]
  (let [text (str/replace (line grant) #"\s+" " ")]
    (if (> (count text) 96) (str (subs text 0 95) "…") text)))

(defn facts [{:keys [policy paths settings search? operations]}]
  (let [{:keys [mode grants commands search]} @policy
        tools (:executables settings)]
    (cond-> {:mode mode
             :allowed (into (mapv (fn [argv] (short-line {:outside-sandbox argv})) commands) (map short-line) grants)}
      search? (assoc :web-search search)
      (contains? operations "policy/check") (assoc :command-policy true)
      (seq tools) (assoc :executables (vec tools))
      (seq @paths) (assoc :read-only (vec @paths)))))

(defn text [{:keys [mode allowed web-search command-policy executables read-only]}]
  (str "Mode: " (name mode) " · host grants: " (count allowed)
       (when web-search (str " · web search: " (name web-search)))
       (when command-policy " · command policy on")
       (when executables (str "\nExecutables: " (str/join ", " executables)))
       (when read-only (str "\nRead-only: " (str/join ", " read-only)))))

(def command
  {:repl? true :args "[:workspace|:full|:auto|:ask|:reset|:keep|:forget]"
   :help "Show or change approvals. Full still enforces policy and asks about sign-ins and sensitive pushes. Keep saves approvals for this project"
   :suggest (fn [_ part] (commands/matching part [:workspace :full :auto :ask :reset :keep :forget]))
   :run (fn ([{:keys [session]}] (facts session))
          ([_ mode]
           (case mode
             "keep" {:kept (client/keep-grants! true)}
             "forget" (do (client/keep-grants! false) {:kept 0})
             (do (client/permit! (keyword mode))
                 (when (= mode "auto") (client/tell! :withdraw :skip))
                 (facts @client/current)))))
   :show (fn [{:keys [ui]} {:keys [kept allowed] :as facts}]
           (term/message! ui (cond
                               (nil? kept) (str/join "\n" (cons (text facts) (map #(str "  " %) allowed)))
                               (zero? kept) "No approvals are kept. This session still has its own until (permissions :reset)."
                               :else (str "Kept for this project: " kept " approvals. (permissions :forget) removes them."))))})
