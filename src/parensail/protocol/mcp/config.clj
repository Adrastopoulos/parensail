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

(defn environment-file
  "The .env file beside an imported file, or nil. The program that owns both takes
  the variables of the file from there."
  [file]
  (let [env (io/file (.getParentFile (.getAbsoluteFile (io/file file))) ".env")]
    (when (.isFile env) env)))

(defn- variables [file]
  (into {} (for [line (some-> (environment-file file) slurp str/split-lines)
                 :let [[_ name value] (re-matches #"\s*(?:export\s+)?([A-Za-z_]\w*)\s*=\s*(.*?)\s*" line)]
                 :when name
                 :let [[_ single double] (re-matches #"(?:'([^']*)'|\"([^\"]*)\")\s*(?:#.*)?" value)]]
             [name (or single double (str/replace value #"(^|\s+)#.*" ""))])))

(defn- filled
  "Replaces ${NAME} and ${NAME:-default} in the strings of value. A name that is not
  set stays as it is."
  [variables value]
  (cond
    (string? value) (str/replace value #"\$\{([^}:]+)(?::-([^}]*))?\}"
                                 (fn [[text name default]]
                                   (let [found (or (System/getenv name) (variables name))]
                                     (if default (or (not-empty found) default) (or found text)))))
    (map? value) (update-vals value #(filled variables %))
    (vector? value) (mapv #(filled variables %) value)
    :else value))

(defn- client
  "The registered client. A secret whose variable is not set keeps the name, so that
  the sign-in can say what is missing."
  [oauth]
  (let [{:keys [client-secret] :as client}
        (into {} (for [[k field] {"clientId" :client-id "clientSecret" :client-secret
                                  "callbackPort" :port "redirectUri" :redirect-uri "scope" :scope}
                       :when (contains? oauth k)]
                   [field (oauth k)]))
        [_ missing] (re-matches #"\$\{([^}:]+)\}" (str client-secret))]
    (if missing (-> client (dissoc :client-secret) (assoc :client-secret-env missing)) client)))

(defn- profile [{:strs [url headers oauth command args env]}]
  (if url
    (cond-> {:url url}
      headers (assoc :headers (update-vals headers header))
      oauth (assoc :oauth (client oauth)))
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
        ;; A shell fills in the variables of a header command itself.
        fill #(reduce (fn [server field] (cond-> server (contains? server field) (update field (partial filled (variables file)))))
                      % ["url" "oauth" "command" "args"])
        servers (try (get (json/read-str (slurp file)) "mcpServers")
                     (catch Exception e (throw (ex-info "Cannot read :mcp-file as JSON." {} e))))]
    (when-not (map? servers) (throw (ex-info "Expected mcpServers in :mcp-file." {})))
    (into overrides (for [[id server] servers
                          :when (and (not= false (get server "enabled")) (not (contains? overrides (keyword id))))]
                      [(keyword id) (profile (fill server))]))))
