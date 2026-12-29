(ns parensail.ui.approval
  "What a person reads before they consent. Only the core shows this."
  (:require [clojure.string :as str]
            [parensail.ui.command-line :as command-line]
            [parensail.ui.pager :as pager]
            [parensail.security.permissions :as permissions]))

(defn offers?
  "Whether the person can answer with :session or :wide."
  [action answer]
  (contains? (permissions/scopes action) answer))

(defn- rights [{:keys [web mcp code host]}]
  (str/join ", " (concat (when web ["the web"]) (map #(str "MCP " %) mcp) (when code ["code navigation"]) (when host ["host commands"]))))

(defn- describe [{:keys [cell outside-sandbox cwd language-server GET search provider limit mcp tool arguments agent write? add-dir same-project? model
                         read-session save-definitions login widen control continue push remote url rewrite? changes hook] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    widen (str widen "\nParensail's live code was changed in this session, so confirm that you asked for this.")
    control (str "Run " control "?\nCode in the REPL calls this. A call that you type as a line of its own runs without this question.")
    continue (str "Changed live code has sent " continue " model requests since your last key. Continue?")
    login (str "Sign in to " login " in your browser?\nThe agent can then use its tools with your account, within your other permissions.\n" url)
    push (str (if rewrite? "Rewrite" "Push to") " branch " (pr-str push) " on " remote " (" url ")"
              (when rewrite? ". Commits that are only on the remote are removed from the branch.")
              (when changes (str "\n" changes)))
    (:watch-pr action) (str "Watch " (:watch-pr action) " with your GitHub account?\nRead pull request status and required checks with gh.")
    hook (str "Run the " hook " hook of this project outside the sandbox?\n"
              "It can run any command that the project's files name, with your account.")
    read-session (str "Share text from saved conversation " read-session " with this agent and its model?\n"
                      "Read only · " (pr-str (:selection action)))
    save-definitions (str "Keep these changes to Parensail for all later sessions?\n" save-definitions)
    outside-sandbox (str "Run on host: " (command-line/text outside-sandbox)
                         (when cwd (str "\nIn " (pr-str (str cwd))))
                         (when (= ["git" "commit"] (take 2 outside-sandbox))
                           "\nIts hooks can run any command that the project's files name, with your account.")
                         (when language-server
                           (str "\nThe " language-server " server runs this project's build with your account and network access."
                                " It may execute code from the project. Permission lasts until reset or a change of mode.")))
    GET (str "HTTP GET " (pr-str GET))
    search (str "Search via " provider " · " limit " results\n  " (pr-str search))
    mcp (str "MCP " (symbol mcp) " · " (or tool "list tools") (when arguments (str " " (pr-str arguments))))
    agent (str "Start an agent that " (if write? "writes on its own branch" "only reads")
               (when-let [more (:rights action)] (str " and can use " (rights more))) " · " model "\n" agent)
    add-dir (str "Let the agent also change files in " (pr-str add-dir) "?"
                 (when same-project? "\nIt is a worktree of this repository."))
    (:list-peers action) "Show this agent the titles and directories of your other open chats?"
    (:peer action) (str "Send this to the agent of chat " (subs (:peer action) 0 8) " in " (pr-str (:workspace action)) "?\n" (:message action))
    :else (pr-str action)))

(defn panel [action]
  (assoc (pager/document (if (:cell action) "Cell approval" "Action approval") (str (when-let [id (:agent-id (meta action))] (str "Agent " id " asks. ")) (describe action)))
         :literal? true :scopes (permissions/scopes action)))

(defn layout [request cols height]
  ;; Leave the composer usable even for long cells or MCP arguments.
  (pager/layout request cols (min 11 height)))

(def move pager/move)

(defn visible [{:keys [scopes offset end rows] :as request} width]
  (let [lines (:lines (pager/visible request))
        page (when (pos? end) (str "   PgUp/Dn " (inc offset) "–" (+ offset (count lines)) "/" (count rows)))
        {:keys [session wide]} scopes
        ;; The scope of a longer answer must be readable, so it can take its own row.
        longer (cond-> [] session (conj (str "Alt+A always " (:label session))) wide (conj (str "Alt+S always " (:label wide))))
        short-form (str "Alt+Y allow   Alt+N deny" page)
        one-row (str/join "   " (cons short-form longer))]
    {:lines lines
     :controls (if (<= (count one-row) width)
                 [one-row]
                 (into [short-form] (map #(if (<= (count %) width) % (str (subs % 0 (max 0 (dec width))) "…"))) longer))}))
