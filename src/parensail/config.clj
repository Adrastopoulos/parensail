(ns parensail.config
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn read-config [path]
  ;; Project files are editable by the worker. Never discover executable settings there.
  (let [path (or path (System/getenv "PARENSAIL_CONFIG"))
        file (cond
               (not path) (io/file (or (System/getenv "XDG_CONFIG_HOME")
                                       (io/file (System/getProperty "user.home") ".config"))
                                   "parensail" "config.edn")
               (.isAbsolute (io/file path)) (io/file path)
               :else (io/file (System/getProperty "parensail.workspace" ".") path))]
    (if (or path (.exists file))
      (let [config (edn/read-string (slurp file))]
        (when-not (map? config) (throw (ex-info "Expected a configuration map." {})))
        (when (and (contains? config :tool-history-chars) (not (pos-int? (:tool-history-chars config))))
          (throw (ex-info "Expected a positive integer for :tool-history-chars." {})))
        (if-let [init (:init-file config)]
          (assoc config :init (slurp (io/file (.getParentFile (.getAbsoluteFile file)) init)))
          config))
      {})))

(defn settings [config opts env]
  (let [provider (or (:provider opts) (env "PARENSAIL_PROVIDER")
                     (when-not (env "PARENSAIL_BASE_URL") (:provider config)))
        profile (if provider
                  (or (get-in config [:providers (keyword provider)])
                      (throw (ex-info (str "Unknown provider: " provider) {})))
                  {:protocol (keyword (or (env "PARENSAIL_PROTOCOL") "openai-chat"))
                   :base-url (env "PARENSAIL_BASE_URL")})]
    (assoc config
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
