(ns parensail.config
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- default-dir []
  (io/file (or (System/getenv "XDG_CONFIG_HOME") (io/file (System/getProperty "user.home") ".config"))
           "parensail"))

(defn- guidance-root [path]
  (cond
    (nil? path) (default-dir)
    (and (string? path) (str/starts-with? path "~/"))
    (io/file (System/getProperty "user.home") (subs path 2))
    (and (string? path) (.isAbsolute (io/file path))) (io/file path)
    :else (throw (ex-info ":guidance-dir must be an absolute path or start with ~/." {}))))

(defn read-config [path]
  ;; Project files are editable by the worker. Never discover executable settings there.
  (let [path (or path (System/getenv "PARENSAIL_CONFIG"))
        file (cond
               (not path) (io/file (default-dir) "config.edn")
               (.isAbsolute (io/file path)) (io/file path)
               :else (io/file (System/getProperty "parensail.workspace" ".") path))]
    (if (or path (.exists file))
      (let [config (edn/read-string (slurp file))]
        (when-not (map? config) (throw (ex-info "Expected a configuration map." {})))
        (when (and (contains? config :executables) (not (vector? (:executables config))))
          (throw (ex-info "Expected a vector of file paths for :executables." {})))
        (doseq [key [:tool-history-chars :answer-history-chars :command-timeout-seconds]]
          (when (and (contains? config key) (not (pos-int? (get config key))))
            (throw (ex-info (str "Expected a positive integer for " key ".") {}))))
        (if-let [init (:init-file config)]
          (assoc config :init (slurp (io/file (.getParentFile (.getAbsoluteFile file)) init)))
          config))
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
                   :base-url (env "PARENSAIL_BASE_URL")})]
    (assoc config
           :guidance-dir (guidance-root (:guidance-dir config))
           :user-home (when-not (:guidance-dir config) (user-home env))
           :provider provider :profile profile
           :model-override (:model opts) :effort-override (:effort opts)
           :model (or (:model opts) (env "PARENSAIL_MODEL") (:model profile) (:model config))
           :effort (or (:effort opts) (env "PARENSAIL_EFFORT") (:effort profile) (:effort config)))))

(defn connection-options [{:keys [profile provider]} env]
  (let [{:keys [protocol base-url api-key-env]} profile
        api-key (cond api-key-env (env api-key-env)
                      (not provider) (env "PARENSAIL_API_KEY"))]
    (when (str/blank? base-url)
      (throw (ex-info "Set PARENSAIL_BASE_URL or choose a configured provider." {})))
    (when (and api-key-env (str/blank? api-key))
      (throw (ex-info (str "Missing credential environment variable: " api-key-env) {})))
    {:base-url base-url :protocol (or protocol :openai-chat) :api-key api-key}))
