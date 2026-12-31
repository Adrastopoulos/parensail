(ns parensail.config
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.config.plugins :as plugins]
            [parensail.hooks :as hooks]
            [parensail.protocol.mcp.config :as mcp-config]
            [parensail.security.policy :as policy])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.net URI URISyntaxException]))

(defn- default-dir []
  (io/file (or (System/getenv "XDG_CONFIG_HOME") (io/file (System/getProperty "user.home") ".config"))
           "parensail"))

(defn default-file
  "Where the settings are if nobody names another file."
  ^java.io.File []
  (io/file (default-dir) "config.edn"))

(defn shown
  "A path as the person reads it, with ~ for the home directory."
  [file]
  (let [home (str (System/getProperty "user.home") "/")]
    (if (str/starts-with? (str file) home) (str "~/" (subs (str file) (count home))) (str file))))

(defn- price? [price]
  (and (map? price) (:input price) (:output price)
       (every? #{:input :output :cache-read :cache-write :cache-write-long} (keys price))
       (every? #(and (number? %) (not (neg? %))) (vals price))))

(defn- list-path? [path]
  (and (string? path) (str/starts-with? path "/") (not (str/starts-with? path "//"))
       (try
         (let [uri (URI. path)]
           (and (nil? (.getFragment uri))
                (not-any? #{"." ".."} (str/split (.getPath uri) #"/"))))
         (catch URISyntaxException _ false))))

(defn- route? [route]
  (and (map? route) (every? #{:models :protocol :base-url} (keys route))
       (string? (:models route)) (not (str/blank? (:models route)))
       (keyword? (:protocol route))
       (string? (:base-url route ""))))

(defn settings-file
  "The file with the settings. path is the one that the person named, or nil."
  ^java.io.File [path]
  (let [path (or path (System/getenv "PARENSAIL_CONFIG"))]
    (cond
      (not path) (default-file)
      (.isAbsolute (io/file path)) (io/file path)
      :else (io/file (System/getProperty "parensail.workspace" ".") path))))

(defn- read-settings [file]
  (with-open [in (LineNumberingPushbackReader. (io/reader file))]
    (let [config (try (edn/read {:eof nil} in)
                      (catch RuntimeException e
                        ;; The message of the reader can quote a key from the file.
                        (let [line (or (second (re-find #"starting at line (\d+)" (str (ex-message e)))) (.getLineNumber in))]
                          (throw (ex-info (str "The settings in " file " are not valid EDN. Look near line " line " for a bracket or a quote that is missing.") {})))))]
      (when-not (map? config) (throw (ex-info (str "The settings in " file " must be a map in { }.") {})))
      config)))

(defn read-config [path]
  ;; Project files are editable by the worker. Never discover executable settings there.
  (let [file (settings-file path)]
    (if (or path (System/getenv "PARENSAIL_CONFIG") (.exists file))
      (let [config (read-settings file)]
        (when (and (contains? config :executables) (not (vector? (:executables config))))
          (throw (ex-info "Expected a vector of file paths for :executables." {})))
        (when (and (contains? config :plugins) (not (vector? (:plugins config))))
          (throw (ex-info "Expected a vector of folders for :plugins." {})))
        (doseq [key [:command-timeout-seconds]]
          (when (and (contains? config key) (not (pos-int? (get config key))))
            (throw (ex-info (str "Expected a positive integer for " key ".") {}))))
        (when-not (or (nil? (:providers config)) (map? (:providers config)))
          (throw (ex-info "Expected :providers to be a map of profiles." {})))
        (doseq [scope (cons config (vals (:providers config)))
                :let [windows (:context-windows scope {})]]
          (when-not (and (map? windows) (every? string? (keys windows)) (every? pos-int? (vals windows)))
            (throw (ex-info "Expected :context-windows to map model ID strings to positive token counts." {}))))
        (doseq [[id {:keys [list routes]}] (:providers config)]
          (when-not (or (nil? list) (list-path? list))
            (throw (ex-info (str "Expected :list of " id " to be an address below :base-url, such as \"/models\".") {})))
          (when-not (or (nil? routes) (and (vector? routes) (every? route? routes)))
            (throw (ex-info (str "Expected :routes of " id " to be a vector of {:models \"claude-*\" :protocol :anthropic-messages}, with optional :base-url.") {}))))
        (doseq [scope (cons config (vals (:providers config)))
                :let [prices (:prices scope {})]]
          (when-not (and (map? prices) (every? string? (keys prices)) (every? price? (vals prices)))
            (throw (ex-info "Expected :prices to map model ID strings to {:input n :output n}, with optional :cache-read, :cache-write and :cache-write-long." {}))))
        (let [beside #(io/file (.getParentFile (.getAbsoluteFile file)) %)
              keys-beside #(cond-> % (:api-key-file %) (update :api-key-file (comp str beside)))
              config (cond-> config (:providers config) (update :providers update-vals keys-beside))
              private (cond-> (into [file] (keep :api-key-file) (vals (:providers config)))
                        (:policy-file config) (conj (beside (:policy-file config)))
                        (:hooks-file config) (conj (beside (:hooks-file config)))
                        (:mcp-file config) (into (let [file (mcp-config/source (:mcp-file config))]
                                                   (cons file (some-> (mcp-config/environment-file file) list)))))]
          (cond-> config
            (or (next private) (:mcp-file config) (:policy-file config) (:hooks-file config)) (assoc :private-files private)
            (:hooks-file config) (as-> config (let [file (beside (:hooks-file config))]
                                                (assoc config :hooks-file file :hooks (hooks/read-hooks file))))
            (:init-file config) (assoc :init (slurp (beside (:init-file config))))
            (:policy-file config) (assoc :command-policy (policy/read-policy (beside (:policy-file config))))
            (:mcp-file config) (assoc :mcp (mcp-config/servers (:mcp-file config) (:mcp config {})))
            (:plugins config) (as-> config (let [{:keys [plugins mcp notes]} (plugins/load! (:plugins config))]
                                             (-> (assoc config :plugins plugins :plugin-notes notes)
                                                 (update :mcp #(merge mcp %))))))))
      {})))

(defn- user-home [env]
  (let [home (env "HOME")]
    (if (and (string? home) (.isAbsolute (io/file home)))
      (io/file home)
      (io/file (System/getProperty "user.home")))))

(defn settings [config opts env]
  (let [provider (or (:provider opts) (env "PARENSAIL_PROVIDER")
                     (when-not (env "PARENSAIL_BASE_URL") (:provider config)))
        profile (if provider
                  (or (get-in config [:providers (keyword provider)])
                      (throw (ex-info (str "Unknown provider: " provider) {})))
                  {:protocol (keyword (or (env "PARENSAIL_PROTOCOL") "openai-chat"))
                   :base-url (env "PARENSAIL_BASE_URL")})
        effort (or (:effort opts) (env "PARENSAIL_EFFORT") (:effort profile) (:effort config))]
    (when (= "persistent" effort)
      (throw (ex-info "Persistent is a way to work on a long task, not an effort level. Use --persist TIME or (persist \"8h\" \"goal\")." {})))
    (assoc config
           :settings-file (settings-file (:config opts))
           :guidance-dir (default-dir)
           :user-home (user-home env)
           :provider provider :profile profile
           :model-override (:model opts) :effort-override (:effort opts)
           :model (or (:model opts) (env "PARENSAIL_MODEL") (:model profile) (:model config))
           :effort effort)))

(defn context-window
  "Returns the configured context window of exactly this model ID in tokens, or
  nil. The active provider profile takes precedence over the top level."
  [settings model]
  (or (get-in settings [:profile :context-windows model])
      (get-in settings [:context-windows model])))

(defn price
  "Returns the configured price of exactly this model ID for a million tokens, or nil.
  The active provider profile takes precedence over the top level."
  [settings model]
  (or (get-in settings [:profile :prices model])
      (get-in settings [:prices model])))

(defn connection-options [{:keys [profile provider settings-file]} env]
  (when-let [endpoint (some #(when (and (keyword? %) (not= :base-url %) (str/ends-with? (name %) "-url")) %) (keys profile))]
    (throw (ex-info (str "Replace " endpoint " for " provider " in " (shown (or settings-file (default-file)))
                         " with a :routes entry using :openai-responses. See `parensail help settings`.") {})))
  (let [file (or settings-file (default-file))
        setup (if (= file (default-file)) "parensail setup" (str "parensail --config '" file "' setup"))
        {:keys [protocol base-url api-key-env api-key-file list routes]} profile
        api-key (cond api-key-env (env api-key-env)
                      api-key-file (try (str/trim (slurp api-key-file))
                                        (catch java.io.IOException _ (throw (ex-info (str "Cannot read the API key in " api-key-file ".") {}))))
                      (not provider) (env "PARENSAIL_API_KEY"))]
    (when (str/blank? base-url)
      (throw (ex-info (str "No model service is set. `" setup "` asks for one, or name it in " file " or PARENSAIL_BASE_URL.") {})))
    (when (and api-key-env (str/blank? api-key))
      (throw (ex-info (str "Missing credential environment variable: " api-key-env ". Set it, or use `" setup "`.") {})))
    (cond-> {:base-url base-url :protocol (or protocol :openai-chat) :api-key api-key}
      list (assoc :list list)
      routes (assoc :routes routes))))
