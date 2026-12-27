(ns parensail.commands.access.permissions
  (:require [clojure.string :as str]
            [parensail.client :as client]
            [parensail.command-line :as command-line]
            [parensail.commands :as commands]))

(defn summary [{:keys [policy paths settings search! operations]}]
  (let [{:keys [mode grants commands search]} @policy
        tools (:executables settings)]
    (str "Mode: " (name mode) " · host grants: " (+ (count grants) (count commands))
         (when search! (str " · web search: " (name search)))
         (when (contains? operations "policy/check") " · command policy on")
         (when (seq tools) (str "\nExecutables: " (str/join ", " tools)))
         (when (seq @paths) (str "\nRead-only: " (str/join ", " @paths))))))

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

(def command
  {:repl? true :args "[workspace|full|auto|ask|reset|keep|forget]"
   :help "Change approvals. Full still enforces policy and asks about sign-ins and sensitive pushes. Keep saves approvals for this project"
   :suggest (fn [_ arg] (commands/matching arg ["workspace" "full" "auto" "ask" "reset" "keep" "forget"]))
   :run (fn [{:keys [say]} arg]
          (case arg
            nil nil
            "keep" (say (str "Kept for this project: " (client/keep-grants! true) " approvals. /permissions forget removes them."))
            "forget" (do (client/keep-grants! false) (say "Kept approvals removed. This session still has its own until /permissions reset."))
            (do (client/permit! (keyword arg))
                (when (= arg "auto") (client/tell! :withdraw :skip))))
          (when-not (#{"keep" "forget"} arg)
            (let [{:keys [policy] :as session} @client/current]
              (say (str (summary session)
                        (when-not arg
                          (apply str (map #(str "\n  " (short-line %))
                                          (concat (map (fn [argv] {:outside-sandbox argv}) (:commands @policy))
                                                  (:grants @policy))))))))))})
