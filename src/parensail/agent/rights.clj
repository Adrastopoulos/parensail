(ns parensail.agent.rights
  "What an agent can use besides its workspace. The main agent can only give what
  it has itself, and each action still passes the permissions of the session."
  (:require [clojure.string :as str]
            [parensail.capabilities :as capabilities]
            [parensail.session.media :as media]
            [parensail.workspace.code :as code]))

(defn- missing! [text] (throw (ex-info (str "This session has no " text " to give.") {})))

(defn wanted
  "The rights in the options of agent/spawn, or nil."
  [{:keys [web mcp commands navigation]} {want-web "web" servers "mcp" want-code "code" host "host"}]
  (when-not (every? #(or (nil? %) (boolean? %)) [want-web want-code host]) (throw (ex-info "Use true for :web, :code and :host." {:argument true})))
  (when-not (or (nil? servers) (and (vector? servers) (every? string? servers))) (throw (ex-info "Name the servers, as in :mcp [\"linear\"]." {:argument true})))
  (when (and want-web (not web)) (missing! "web access"))
  (when (and want-code (not navigation)) (missing! "code navigation"))
  (when (and host (not commands)) (missing! "host commands"))
  (when-let [unknown (seq (remove #(contains? mcp (keyword %)) servers))] (missing! (str "MCP server " (str/join ", " unknown))))
  (not-empty (cond-> {} want-web (assoc :web true) (seq servers) (assoc :mcp servers) want-code (assoc :code true) host (assoc :host true))))

(defn open
  "The :operations for these rights in dir, and :close! to end what they opened.
  attach! takes an image that a server returned."
  [{:keys [approve-for web mcp commands navigation workspace] :as session} rights id dir attach!]
  (if-not rights
    {:operations {} :close! (constantly nil)}
    (let [approve (approve-for id)
          session (-> (dissoc session :git :event! :web-results)
                      (assoc :approve approve :workspace dir :dirs (atom []) :paths (atom [])
                             :web (when (:web rights) web) :commands (when (:host rights) commands)
                             :mcp (select-keys mcp (map keyword (:mcp rights)))
                             :attach-image! #(attach! (media/from-base64 %))))
          ;; A reader shares the language servers of the session. A worktree has other files.
          own (when (and (:code rights) (not= dir workspace)) (code/open (assoc session :event! (constantly nil))))]
      {:operations (cond-> (dissoc (capabilities/operations session) "project/run")
                     (:code rights) (into (code/operations (or own navigation) session)))
       :close! #(when own (code/close! own))})))
