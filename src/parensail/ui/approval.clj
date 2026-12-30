(ns parensail.ui.approval
  "What a person reads before they consent. Only the core shows this."
  (:require [clojure.string :as str]
            [parensail.workspace.command-line :as command-line]
            [parensail.ui.markdown :as markdown]
            [parensail.ui.pager :as pager]
            [parensail.security.permissions :as permissions]))

(defn options
  "The answers to a request, each with its :key, its :text and the :answer that it gives."
  [action]
  (let [{:keys [session project]} (permissions/scopes action)
        named (fn [{:keys [rules]}] (cond rules (str/join ", " rules) (:outside-sandbox action) "this command" (:peer action) "messages to this chat" :else "this"))]
    (cond-> [{:key "y" :answer true :text "Yes"}]
      session (conj {:key "a" :answer :session :text (str "Yes, and don't ask again for " (named session) " in this session")})
      project (conj {:key "p" :answer :project :text (str "Yes, and don't ask again for " (named project) " in this project")})
      true (conj {:key "n" :answer false :text "No"}))))

(defn- describe [{:keys [cell outside-sandbox cwd language-server GET search provider limit mcp tool arguments add-dir same-project?
                         read-session save-definitions login widen control continue url] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    widen (str widen "\nParensail's live code was changed in this session, so confirm that you asked for this.")
    control (str "Run " control "?\nCode in the REPL calls this. A call that you type as a line of its own runs without this question.")
    continue (str "Changed live code has sent " continue " model requests since your last key. Continue?")
    login (str "Sign in to " login " in your browser?\nThe agent can then use its tools with your account, within your other permissions.\n" url)
    read-session (str "Share text from saved conversation " read-session " with this agent and its model?\n"
                      "Read only · " (pr-str (:selection action)))
    save-definitions (str "Keep these changes to Parensail for all later sessions?\n" save-definitions)
    outside-sandbox (str "Run on host: " (command-line/text outside-sandbox)
                         (when cwd (str "\nIn " (pr-str (str cwd))))
                         (when (re-find #"\bgit (?:commit|push)\b" (command-line/text outside-sandbox))
                           "\nIts hooks can run any command that the project's files name, with your account.")
                         (when language-server
                           (str "\nThe " language-server " server runs this project's build with your account and network access."
                                " It may execute code from the project. Permission lasts until reset or a change of mode.")))
    GET (str "HTTP GET " (pr-str GET))
    search (str "Search via " provider " · " limit " results\n  " (pr-str search))
    mcp (str "MCP " (symbol mcp) " · " tool (when arguments (str " " (pr-str arguments))))
    add-dir (str "Let the agent also change files in " (pr-str add-dir) "?"
                 (when same-project? "\nIt is a worktree of this repository."))
    (:list-peers action) "Show this agent the titles and directories of your other open chats?"
    (:peer action) (str "Send this to the agent of chat " (subs (:peer action) 0 8) " in " (pr-str (:workspace action)) "?\n" (:message action))
    :else (pr-str action)))

(defn question [action]
  (str (when-let [rule (:rule (meta action))] (str "The rule " rule " asks. "))
       (when-let [id (:agent-id (meta action))] (str "Agent " id " asks. ")) (describe action)))

(defn panel [action]
  (assoc (pager/document (if (:cell action) "Cell approval" "Action approval") (question action))
         :literal? true :options (options action) :chosen 0))

(defn layout [request cols height]
  ;; Leave the composer usable even for long cells or MCP arguments.
  (pager/layout request cols (min 11 height)))

(def move pager/move)

(defn choose
  "Moves the mark in the menu by one answer."
  [{:keys [options chosen] :as request} step]
  (assoc request :chosen (mod (+ chosen step) (count options))))

(defn answer
  "The option for a key: its letter, Enter for the marked one, or Esc for no."
  [{:keys [options chosen]} token]
  (case token
    ("\r" "\n") (nth options chosen)
    "\u001b" (peek options)
    (some #(when (= (str/lower-case token) (:key %)) %) options)))

(defn visible [{:keys [options chosen offset end rows] :as request} width]
  (let [lines (:lines (pager/visible request))
        page (when (pos? end) (str "PgUp/Dn " (inc offset) "–" (+ offset (count lines)) "/" (count rows)))]
    {:lines lines
     ;; What an answer allows must be readable in full, so it takes the rows that it needs.
     :controls (into (if page [page] [])
                     (mapcat (fn [i {:keys [key text]}]
                               (let [[start & more] (markdown/literal-lines text (max 1 (- width 6)))]
                                 (cons (str (if (= i chosen) "› " "  ") key "   " start) (map #(str "      " %) more))))
                             (range) options))}))
