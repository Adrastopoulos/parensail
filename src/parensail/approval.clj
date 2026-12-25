(ns parensail.approval
  "What a person reads before they consent. Only the core shows this."
  (:require [clojure.string :as str]
            [parensail.pager :as pager]))

(defn reusable? [action]
  (not (or (:cell action) (:operator? action) (:save-definitions action) (:widen action) (:continue action))))

(defn- describe [{:keys [cell outside-sandbox cwd GET search provider limit mcp tool arguments read-only-review model
                         read-session save-definitions widen continue] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    widen (str widen "\nParensail's live code was changed in this session, so confirm that you asked for this.")
    continue (str "Changed live code has sent " continue " model requests since your last key. Continue?")
    read-session (str "Share text from saved conversation " read-session " with this agent and its model?\n"
                      "Read only · " (pr-str (:selection action)))
    save-definitions (str "Keep these changes to Parensail for all later sessions?\n" save-definitions)
    outside-sandbox (str "Run on host: " (str/join " " (map pr-str outside-sandbox))
                         (when cwd (str "\nIn " (pr-str (str cwd)))))
    GET (str "HTTP GET " (pr-str GET))
    search (str "Search via " provider " · " limit " results\n  " (pr-str search))
    mcp (str "MCP " (symbol mcp) " · " (or tool "list tools") (when arguments (str " " (pr-str arguments))))
    read-only-review (str "Start read-only reviewer " model ": " read-only-review)
    :else (pr-str action)))

(defn panel [action]
  (assoc (pager/document (if (:cell action) "Cell approval" "Action approval") (describe action))
         :literal? true :reusable? (reusable? action)))

(defn layout [request cols height]
  ;; Leave the composer usable even for long cells or MCP arguments.
  (pager/layout request cols (min 11 height)))

(def move pager/move)

(defn visible [{:keys [reusable? offset end rows] :as request} width]
  (let [lines (:lines (pager/visible request))
        page (when (pos? end) (str "   PgUp/Dn " (inc offset) "–" (+ offset (count lines)) "/" (count rows)))
        long-form (str "Alt+Y allow   Alt+N deny" (when reusable? "   Alt+A allow for session") page)
        short-form (str "Alt+Y/N" (when reusable? "/A") page)]
    {:lines lines :controls (if (<= (count long-form) width) long-form short-form)}))
