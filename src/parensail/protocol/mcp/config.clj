(ns parensail.protocol.mcp.config
  "Import only a file the person explicitly named. Both server commands and
  commands that supply headers run on the host. No workspace discovery."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- header [value]
  (when-not (and (string? value) (str/starts-with? value "!") (not (str/blank? (subs value 1))))
    (throw (ex-info "Imported headers must use !command, not literal credentials." {})))
  (subs value 1))

(defn- profile [{:strs [url headers oauth command args env]}]
  (if url
    (cond-> {:url url}
      headers (assoc :headers (update-vals headers header))
      oauth (assoc :oauth (into {} (for [[k field] {"clientId" :client-id "clientSecret" :client-secret
                                                    "callbackPort" :port "redirectUri" :redirect-uri "scope" :scope}
                                         :when (contains? oauth k)]
                                     [field (oauth k)]))))
    (do
      (when (seq env)
        (throw (ex-info "Use :mcp in config.edn to map stdio environment variables by name." {})))
      (when-not (string? command) (throw (ex-info "An imported MCP server needs a command or URL." {})))
      {:command command :args (or args [])})))

(defn source [path]
  (cond (str/starts-with? path "~/") (io/file (System/getProperty "user.home") (subs path 2))
        (.isAbsolute (io/file path)) (io/file path)
        :else (throw (ex-info ":mcp-file must be an absolute path or start with ~/." {}))))

(defn servers [path overrides]
  (let [file (source path)
        servers (try (get (json/read-str (slurp file)) "mcpServers")
                     (catch Exception e (throw (ex-info "Cannot read :mcp-file as JSON." {} e))))]
    (when-not (map? servers) (throw (ex-info "Expected mcpServers in :mcp-file." {})))
    (into overrides (for [[id server] servers
                          :when (and (not= false (get server "enabled")) (not (contains? overrides (keyword id))))]
                      [(keyword id) (profile server)]))))
