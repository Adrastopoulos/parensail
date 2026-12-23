(ns parensail.capabilities
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.host :as host]
            [parensail.mcp :as mcp]))

(defn- server-id [servers id]
  (when-not (and (string? id) (contains? servers (keyword id)))
    (throw (ex-info "Unknown MCP server. Use (mcp/servers)." {})))
  (keyword id))

(defn- public-result [{:keys [env token-env]} response]
  ;; A server can echo a header or process environment in a successful result.
  (let [values (->> (cond-> (vals env) token-env (conj token-env))
                    (keep #(System/getenv %)) (remove str/blank?) (sort-by count >))]
    (if (seq values)
      (walk/postwalk (fn [x]
                       (if (string? x)
                         (reduce #(str/replace %1 %2 "[redacted]") x values)
                         x)) response)
      response)))

(defn- mcp-operations [{:keys [mcp approve clients]}]
  (let [servers (vec (sort (map name (keys mcp))))]
    {"mcp/servers" {:usage (str "(mcp/servers) => " (pr-str servers))
                    :invoke (fn [] servers)}
     "mcp/tools" {:usage "(mcp/tools server) lists tool names, descriptions and input schemas"
                  :invoke (fn [id]
                            (let [server (server-id mcp id)]
                              (host/approve! approve {:mcp server :request :list-tools})
                              (public-result (mcp server) (mcp/tools clients server))))}
     "mcp/call" {:usage "(mcp/call server \"tool_name\" {:arg value})"
                 :invoke (fn [id tool args]
                           (let [server (server-id mcp id)]
                             (when-not (and (string? tool) (map? args))
                               (throw (ex-info "Expected a tool name and an argument map." {})))
                             (host/approve! approve {:mcp server :tool tool :arguments args})
                             (public-result (mcp server) (mcp/call clients server tool args))))}}))

(defn operations [{:keys [mcp web commands approve] :as session}]
  ;; This table is both the host allow-list and the source of the worker's bindings.
  (cond-> (sorted-map "project/run"
                      {:usage "(project/run command & args) runs offline in the sandbox. Clojure can use dependencies prepared by install.sh. Returns :exit and :out."
                       :invoke (fn [& args]
                                 (let [emit (:event! session)
                                       progress! (when emit #(emit {:type :output :text %}))]
                                   (when emit (emit {:type :command :args args}))
                                   (let [result (apply host/project (assoc session :progress! progress!) args)]
                                     (when emit (emit (assoc result :type :exit)))
                                     result)))})
    (seq mcp) (into (mcp-operations session))
    web (assoc "web/read" {:usage "(web/read url) performs one GET; returns :status, :body and any :location"
                           :invoke (partial host/fetch approve)})
    commands (assoc "project/home" {:usage "(project/home) returns the host home path (not the worker's user.home)"
                                    :invoke (fn [] (System/getProperty "user.home"))}
                    "host/run" {:usage "(host/run command & args) requests unsandboxed execution. Only use when required for the task. Never retry a failed command outside automatically."
                                :invoke (partial host/run session)})))
