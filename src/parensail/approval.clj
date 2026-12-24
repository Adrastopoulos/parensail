(ns parensail.approval
  "A pending request is part of the live prompt, not an instruction left in scrollback."
  (:require [clojure.string :as str]
            [parensail.pager :as pager]))

(defn reusable? [action]
  (not (or (:cell action) (:operator? action) (:save-definitions action))))

(defn- describe [{:keys [cell outside-sandbox cwd GET search provider limit mcp tool arguments read-only-review model
                         read-session save-definitions] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    read-session (str "Share text from saved conversation " read-session " with this agent and its model?\n"
                      "Read only · " (pr-str (:selection action)))
    save-definitions (str "Save these live definitions for future --dev sessions in " (pr-str cwd) "?\n"
                          save-definitions)
    outside-sandbox (str "Run on host: " (str/join " " (map pr-str outside-sandbox))
                         (when cwd (str "\nIn " (pr-str (str cwd)))))
    GET (str "HTTP GET " (pr-str GET))
    search (str "Search via " provider " · " limit " results\n  " (pr-str search))
    mcp (str "MCP " (symbol mcp) " · " (or tool "list tools") (when arguments (str " " (pr-str arguments))))
    read-only-review (str "Start read-only reviewer " model ": " read-only-review)
    :else (pr-str action)))

(defn panel [{:keys [action token]}]
  (assoc (pager/document (if (:cell action) "Cell approval" "Action approval") (describe action))
         :token token :literal? true :reusable? (reusable? action)))

(defn layout [request cols height]
  ;; Leave the composer usable even for long cells or MCP arguments.
  (pager/layout request cols (min 11 height)))

(defn visible [{:keys [token reusable? offset end rows] :as request} width]
  (let [lines (:lines (pager/visible request))
        page (when (pos? end) (str "  PgUp/Dn " (inc offset) "–" (+ offset (count lines)) "/" (count rows)))
        allow (str "/allow " token)
        deny (str "/deny " token)
        keys (str allow "  Alt+Y    " deny "  Alt+N" (when reusable? "    session  Alt+A"))
        commands (str allow "  " deny)
        controls (cond
                   (<= (+ (count keys) (count page)) width) keys
                   (<= (+ (count commands) (count page)) width) commands
                   :else (str "#" token "  Alt+Y/N"))]
    {:lines lines :controls (str controls page)}))
