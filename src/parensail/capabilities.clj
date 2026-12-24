(ns parensail.capabilities
  (:require [parensail.host :as host]
            [parensail.mcp :as mcp]
            [parensail.web :as web]))

(defn- server-id [servers id]
  (when-not (and (string? id) (contains? servers (keyword id)))
    (throw (ex-info "Unknown MCP server. Use (mcp/servers)." {})))
  (keyword id))

(defn- mcp-operations [{:keys [mcp approve clients]}]
  (let [servers (vec (sort (map name (keys mcp))))]
    {"mcp/servers" {:usage (str "(mcp/servers) => " (pr-str servers))
                    :invoke (fn [] servers)}
     "mcp/tools" {:usage "(mcp/tools server) lists tool names, descriptions and input schemas"
                  :invoke (fn [id]
                            (let [server (server-id mcp id)]
                              (host/approve! approve {:mcp server :request :list-tools})
                              (mcp/redact (mcp server) (mcp/tools clients server))))}
     "mcp/call" {:usage "(mcp/call server \"tool_name\" {:arg value})"
                 :invoke (fn [id tool args]
                           (let [server (server-id mcp id)]
                             (when-not (and (string? tool) (map? args))
                               (throw (ex-info "Expected a tool name and an argument map." {})))
                             (host/approve! approve {:mcp server :tool tool :arguments args})
                             (mcp/redact (mcp server) (mcp/call clients server tool args))))}}))

(defn web-operations [{:keys [web-results event!] :as session}]
  ;; Keep human-initiated searches out of model-visible web/results. Each
  ;; operation set has its own cache; only the public terminal view is shared.
  (let [ops (web/operations session)
        own-results (atom [])]
    (if-let [search (get-in ops ["web/search" :invoke])]
      (-> ops
          (assoc-in ["web/search" :invoke]
                    (fn [& args]
                      (let [sources (apply search args)]
                        (reset! own-results sources)
                        (when web-results (reset! web-results sources))
                        (when event! (event! {:type :sources :sources sources}))
                        sources)))
          (assoc "web/results" {:usage "(web/results) get your latest search results without repeating a query."
                                :invoke (fn [] @own-results)}))
      ops)))

(defn operations [{:keys [mcp web commands approve] :as session}]
  ;; This table is both the host allow-list and the source of the worker's bindings.
  (cond-> (sorted-map "project/run"
                      {:usage "(project/run command & args) runs offline in the sandbox. Clojure can use dependencies prepared by install.sh. Returns :exit and :out."
                       :invoke (fn [& args]
                                 (let [emit (:event! session)
                                       progress! (when emit #(emit {:type :output :text %}))]
                                   (when emit (emit {:type :command :args args}))
                                   (let [result (apply host/project (assoc session :progress! progress!) args)]
                                     (when emit (emit (assoc result :type :exit :workspace (:workspace session))))
                                     result)))})
    (seq mcp) (into (mcp-operations session))
    web (into (web-operations session))
    web (assoc "web/read" {:usage "(web/read url) raw GET: :status :body and any :location"
                           :invoke (partial host/fetch approve)}
               "web/page" {:usage (str "(web/page url) GET and extract readable source text. Continue with (web/page url :next-value)"
                                       " on the last page without another request. Redirects require separate approval. Cite the URL.")
                           :invoke (web/page-reader approve)})
    commands (assoc "project/home" {:usage "(project/home) returns the host home path (not the worker's user.home)"
                                    :invoke (fn [] (System/getProperty "user.home"))}
                    "host/run" {:usage "(host/run command & args) requests unsandboxed execution. Only use when required for the task. Never retry a failed command outside automatically."
                                :invoke (partial host/run session)})))
