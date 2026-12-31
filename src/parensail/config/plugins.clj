(ns parensail.config.plugins
  "Agent Plugins (https://agent-plugins.org) that the settings name. A plugin is a folder
  with skills and MCP servers that other agents can use, too. Its hooks do not run.
  What is wrong in a plugin leaves out only that part, and gives a note for the person."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.protocol.oauth.discovery :as discovery])
  (:import [java.io File IOException]
           [java.net URI]
           [java.nio.file Files InvalidPathException LinkOption]))

(def ^:private versions
  "What this implements. Version 1.1.0 added hooks and the name for display."
  ["1.0.0" "1.1.0"])

(defn- check!
  "Throws the problem with a part of a plugin."
  [ok? & problem]
  (when-not ok? (throw (ex-info (apply str problem) {::problem true}))))

(defmacro ^:private noting
  "The value of body, or nil with a note if a part of the plugin is wrong."
  [notes label & body]
  `(try (do ~@body)
        (catch clojure.lang.ExceptionInfo e#
          (when-not (::problem (ex-data e#)) (throw e#))
          (swap! ~notes conj (str ~label " was not loaded: " (ex-message e#)))
          nil)))

;; Files

(defn- inside
  "The real file at a path below root. Nil if it is missing or leads outside."
  ^File [^File root path]
  (try (let [real (.toRealPath (.toPath (io/file root path)) (make-array LinkOption 0))]
         (when (.startsWith real (.toPath root)) (.toFile real)))
       (catch IOException _ nil)
       (catch InvalidPathException _ nil)))

(defn- there? [^File root name]
  (Files/exists (.toPath (io/file root name)) (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))

(defn- read-object [root name]
  (let [file (inside root name)]
    (check! (and file (.isFile file)) name " is missing or is not a file of the plugin.")
    (let [value (try (json/read-str (slurp file) :extra-data-fn json/on-extra-throw)
                     (catch Exception _ (check! false name " is not valid JSON.")))]
      (check! (map? value) name " must be a JSON object.")
      value)))

(defn- version-of [kind {:strs [$schema]}]
  (let [version (some #(when (= $schema (str "https://agent-plugins.org/schemas/" % "/" kind ".schema.json")) %) versions)]
    (check! version "$schema of " kind ".json does not name version " (str/join " or " versions) " of Agent Plugins.")
    version))

;; The manifest

(def ^:private texts
  #{"$schema" "name" "displayName" "version" "description" "homepage" "repository" "license" "privacyPolicyUrl" "termsOfServiceUrl"})

(defn- name? [text]
  (and (string? text) (<= (count text) 64) (re-matches #"[a-z0-9](?:[a-z0-9.-]*[a-z0-9])?" text) (not (re-find #"--|\.\." text))))

(defn- extensions? [value] (and (map? value) (every? map? (vals value))))

(defn- strings? [value] (and (vector? value) (every? string? value)))

(defn- texts? [value] (and (map? value) (every? string? (vals value))))

(defn- manifest [notes root label]
  (let [{:strs [name author keywords extensions] :as fields} (read-object root "plugin.json")
        version (version-of "plugin" fields)
        unknown (remove (into texts ["author" "keywords" "extensions"]) (keys fields))]
    (check! (name? name) "its name must have 1 to 64 lowercase letters, digits, single hyphens and periods.")
    (doseq [field texts :when (contains? fields field)] (check! (string? (fields field)) field " must be a text."))
    (check! (or (not (contains? fields "author")) (and (texts? author) (every? #{"name" "email" "url"} (keys author))))
            "author can have only the texts name, email and url.")
    (check! (or (not (contains? fields "keywords")) (strings? keywords)) "keywords must be a list of texts.")
    (check! (or (not (contains? fields "extensions")) (extensions? extensions)) "extensions must map names to objects.")
    (when (seq unknown) (swap! notes conj (str label " has unknown fields, which mean nothing: " (str/join ", " (sort unknown)))))
    {:name name :version version :root (str root)}))

;; MCP servers

(defn- expand
  "Fills in the two folders once. Other text that looks like a variable stays."
  [{:keys [root data]} text]
  (str/replace text #"\$\{PLUGIN_(ROOT|DATA)\}" (fn [[_ folder]] (str (if (= "ROOT" folder) root data)))))

(defn- program [{:keys [^File root command]}]
  (if (str/starts-with? command "./")
    (let [file (inside root command)]
      (check! (and file (.isFile file)) "its command is not a file of the plugin.")
      (str file))
    (do (check! (not (re-find #"[/\\\s]" command)) "its command must be the name of a program, or start with ./")
        command)))

(defn- directory [{:keys [root data] :as place} cwd]
  (let [[base path] (cond
                      (nil? cwd) [root "."]
                      (str/starts-with? cwd "./") [root (expand place cwd)]
                      :else (let [[_ folder path] (re-matches #"(?s)\$\{PLUGIN_(ROOT|DATA)\}(?:/(.*))?" cwd)]
                              (check! folder "its cwd must start with ./, ${PLUGIN_ROOT} or ${PLUGIN_DATA}.")
                              [(if (= "ROOT" folder) root data) (expand place (str "./" path))]))
        dir (inside base path)]
    (check! (and dir (.isDirectory dir)) "its cwd is not a folder of the plugin.")
    (str dir)))

(defn- local-server [{:keys [root data] :as place} {:strs [command args env cwd]}]
  (check! (and (string? command) (not (str/blank? command))) "it needs a command.")
  (check! (or (nil? args) (strings? args)) "args must be a list of texts.")
  (check! (or (nil? env) (texts? env)) "env must map names to texts.")
  (check! (not-any? #{"PLUGIN_ROOT" "PLUGIN_DATA"} (keys env)) "env must not set PLUGIN_ROOT or PLUGIN_DATA.")
  (check! (or (nil? cwd) (string? cwd)) "cwd must be a text.")
  {:command (program {:root root :command command}) :args (mapv #(expand place %) args) :cwd (directory place cwd)
   :variables (assoc (update-vals env #(expand place %)) "PLUGIN_ROOT" (str root) "PLUGIN_DATA" (str data))})

(defn- ours?
  "Whether HTTP or the protocol sets this header, which then wins."
  [header]
  (let [header (str/lower-case header)]
    (or (#{"accept" "connection" "content-length" "content-type" "expect" "host" "last-event-id" "upgrade"} header)
        (str/starts-with? header "mcp-"))))

(defn- remote-server [{:strs [url headers]}]
  (check! (and (string? url) (discovery/secure? url) (nil? (.getFragment (URI. url))))
          "its url must be an HTTPS address, or HTTP on this computer, without a user or a fragment.")
  (check! (or (nil? headers)
              (and (texts? headers)
                   (every? #(re-matches #"[!#$%&'*+.^_`|~0-9A-Za-z-]+" %) (keys headers))
                   (every? #(re-matches #"[\t\x20-\x7e]*" %) (vals headers))
                   (or (empty? headers) (apply distinct? (map str/lower-case (keys headers))))))
          "headers must map different names to texts.")
  (cond-> {:url url} (seq headers) (assoc :fixed-headers (into {} (remove (comp ours? key)) headers))))

(defn- server [place {:strs [type extensions] :as fields}]
  (let [known {"stdio" #{"command" "args" "env" "cwd"} "streamable-http" #{"url" "headers"} "sse" #{"url" "headers"}}
        unknown (remove (into #{"type" "extensions"} (known type)) (keys fields))]
    (check! (known type) "its type must be stdio or streamable-http.")
    (check! (not= "sse" type) "its type sse is the old transport, which Parensail does not speak.")
    (check! (empty? unknown) "it has unknown fields: " (str/join ", " (sort unknown)))
    (check! (or (not (contains? fields "extensions")) (extensions? extensions)) "extensions must map names to objects.")
    (doseq [[field value] fields] (check! (some? value) field " must not be null."))
    (if (= "stdio" type) (local-server place fields) (remote-server fields))))

(defn- servers [notes {:keys [name version]} ^File root ^File data label]
  (let [{:strs [mcpServers] :as fields} (read-object root "mcp.json")]
    (check! (= version (version-of "mcp" fields)) "mcp.json is for another version of Agent Plugins than plugin.json.")
    (check! (and (map? mcpServers) (= #{"$schema" "mcpServers"} (set (keys fields)))) "mcp.json can have only $schema and mcpServers.")
    ;; A program of the plugin can expect this folder, and a cwd can be in it.
    (when (seq mcpServers) (.mkdirs data))
    (into {} (for [[id fields] mcpServers
                   :let [found (noting notes (str "The MCP server " (pr-str id) " of " label)
                                       (check! (map? fields) "it must be an object.")
                                       (server {:root root :data (.getCanonicalFile data)} fields))]
                   :when found]
               [(keyword (str name ":" id)) found]))))

;; Plugins

(defn- data-directory []
  (let [state (System/getenv "XDG_STATE_HOME")]
    (io/file (if (and state (.isAbsolute (io/file state))) state (io/file (System/getProperty "user.home") ".local" "state"))
             "parensail" "plugins")))

(defn- directory-of [path]
  (check! (string? path) "expected a path as a text.")
  (let [file (if (str/starts-with? path "~/") (io/file (System/getProperty "user.home") (subs path 2)) (io/file path))]
    (check! (.isAbsolute file) "its path must be absolute or start with ~/.")
    (check! (.isDirectory file) "it is not a folder.")
    (.getCanonicalFile file)))

(defn load!
  "Reads the plugins in these folders. Returns :plugins, each with its :name and :root, the
  MCP servers in :mcp by PLUGIN:SERVER, and :notes about what was left out. Makes the folder
  for the data of a plugin with servers. It is in :data, or beside the saved chats."
  ([paths] (load! paths {:data (data-directory)}))
  ([paths {:keys [data]}]
   (let [notes (atom [])
         loaded (reduce (fn [loaded path]
                          (let [label (str "The plugin " (pr-str path))
                                plugin (noting notes label
                                               (let [root (directory-of path)
                                                     {:keys [name] :as plugin} (manifest notes root label)]
                                                 (check! (not-any? #(= name (:name %)) (:plugins loaded)) "another one has the name " name ".")
                                                 plugin))
                                root (some-> plugin :root io/file)]
                            (cond-> loaded
                              plugin (update :plugins conj (dissoc plugin :version))
                              (and plugin (there? root "mcp.json"))
                              (update :mcp into (noting notes (str "mcp.json of " label)
                                                        (servers notes plugin root (io/file data (:name plugin)) label))))))
                        {:plugins [] :mcp {}} paths)]
     (assoc loaded :notes @notes))))
