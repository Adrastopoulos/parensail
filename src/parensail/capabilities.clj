(ns parensail.capabilities
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.workspace.commit :as commit]
            [parensail.workspace.git :as git]
            [parensail.workspace.host :as host]
            [parensail.protocol.mcp :as mcp]
            [parensail.protocol.mcp.arguments :as arguments]
            [parensail.workspace.web :as web]))

(defn- server-id [servers id]
  (when-not (and (string? id) (contains? servers (keyword id)))
    (throw (ex-info "Unknown MCP server. Use (mcp/servers)." {})))
  (keyword id))

(defn- attach-images
  "Moves the images of an MCP result to the current tool result."
  [attach-image! result]
  (update result :content
          (partial mapv (fn [{:keys [type data] :as item}]
                          (if (and (= "image" type) (string? data))
                            (try {:type "image" :image (attachment/placeholder (attach-image! data))}
                                 (catch clojure.lang.ExceptionInfo e {:type "image" :error (ex-message e)}))
                            item)))))

(defn- brief
  "A tool with the first sentence of its description."
  [{:keys [name description]}]
  (let [text (str/trim (str/replace (first (str/split (str/triml (or description "")) #"\n\s*\n" 2)) #"\s+" " "))
        sentence (or (re-find #"^.*?[.!?](?= \p{Lu}|$)" text) text)]
    (cond-> {:name name}
      (seq sentence) (assoc :description (if (> (count sentence) 160) (str (subs sentence 0 159) "…") sentence)))))

(defn- check-arguments! [server tool args]
  (when-let [problem (when tool (arguments/problem server tool args))]
    (throw (ex-info problem {}))))

(defn- mcp-operations [{:keys [mcp approve clients attach-image!]}]
  (let [clients (mcp/attended clients approve)
        servers (vec (sort (map name (keys mcp))))
        list-tools (fn [id refresh?]
                     (let [server (server-id mcp id)]
                       (mcp/catalog clients server refresh?
                                    #(host/approve! approve {:mcp server :request :list-tools}))))]
    {"mcp/servers" {:usage (str "(mcp/servers) => " (pr-str servers))
                    :invoke (fn [] servers)}
     "mcp/tools" {:usage (str "(mcp/tools server) lists tools. (mcp/tools server \"tool_name\") returns the full description and input schema."
                              " Both use one catalog per connection. (mcp/tools server {:refresh true}) fetches it again.")
                  :invoke (fn ([] (mapv brief (list-tools (when (= 1 (count servers)) (first servers)) false)))
                            ([id] (mapv brief (list-tools id false)))
                            ([id tool]
                             (if (= {"refresh" true} tool)
                               (mapv brief (list-tools id true))
                               (or (some #(when (= tool (:name %)) %) (list-tools id false))
                                   (throw (ex-info "Unknown tool. Use (mcp/tools server) or (mcp/tools server {:refresh true})." {}))))))}
     "mcp/call" {:usage "(mcp/call server \"tool_name\" {:arg value}) attaches images of the answer to this result"
                 :invoke (fn [id tool args]
                           (let [server (server-id mcp id)]
                             (when-not (and (string? tool) (map? args))
                               (throw (ex-info "Expected a tool name and an argument map." {:argument true})))
                             ;; A call that cannot succeed is not worth a question to the person.
                             (check-arguments! id (mcp/known-tool clients server tool) args)
                             (host/approve! approve {:mcp server :tool tool :arguments args})
                             (check-arguments! id (mcp/tool-of-call clients server tool) args)
                             (mcp/redact (mcp server) (attach-images attach-image! (mcp/call clients server tool args)))))}}))

(defn web-operations [{:keys [web-results event! approve] :as session}]
  ;; Keep human-initiated searches out of model-visible web/results. Each
  ;; operation set has its own cache; only the public terminal view is shared.
  (let [ops (web/operations (update session :clients mcp/attended approve))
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

(defn operations [{:keys [mcp web commands approve writes] :as session}]
  ;; This table is both the host allow-list and the source of the worker's bindings.
  (cond-> (sorted-map "project/run"
                      {:usage "(project/run command & args) runs offline in the sandbox, or in an added directory with a last argument {:dir path}. Clojure can use dependencies prepared by install.sh. Returns :exit, :out and :err."
                       :example "(project/run \"git\" \"log\" \"-3\")"
                       :invoke (fn [& args]
                                 (commit/during writes (str/join " " (filter string? args))
                                                (fn [] (host/watched session (filter string? args)
                                                                     #(apply host/project (assoc session :progress! %1 :log %2) args)))))})
    (:git session) (into (git/operations session))
    (and (:git session) (:writes session)) (into (commit/operations session))
    (seq mcp) (into (mcp-operations session))
    web (into (web-operations session))
    web (assoc "web/read" {:example "(web/read \"https://example.org\")" :usage "(web/read url) raw GET: :status, response :headers, the HTML or other :body, and any :location"
                           :invoke (partial host/fetch approve)}
               "web/page" {:example "(web/page \"https://example.org\")" :usage (str "(web/page url) GET and extract readable source text. Continue with (web/page url :next-value)"
                                                                                     " on the last page without another request. Redirects require separate approval. Cite the URL.")
                           :invoke (web/page-reader approve)})
    commands (assoc "project/home" {:usage "(project/home) returns the host home path (not the worker's user.home)"
                                    :invoke (fn [] (System/getProperty "user.home"))}
                    "host/run" {:usage (str "(host/run \"yt-dlp URL -o ~/Downloads/clip.mp4 && ls -l ~/Downloads/clip.mp4\") runs a shell line"
                                            " outside the sandbox, (host/run \"gh\" \"pr\" \"list\") exact arguments. For the network and for files"
                                            " outside the working directory. Returns :exit, :out and :err.")
                                :invoke (fn [& args] (commit/during writes (str/join " " args) #(apply host/run session args)))})))
