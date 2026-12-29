(ns parensail.setup
  "The first start. Asks once for a model service and a model, checks both with
  the service, and writes the settings file. It runs before the interface, on the
  plain terminal."
  (:refer-clojure :exclude [run!])
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.config :as config]
            [parensail.platform :as platform]
            [parensail.provider :as provider])
  (:import [java.io File]
           [java.net InetSocketAddress Socket]
           [java.nio.file FileAlreadyExistsException Files Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private services
  [{:name "Anthropic" :id :anthropic :protocol :anthropic-messages :base-url "https://api.anthropic.com/v1" :key "ANTHROPIC_API_KEY"}
   {:name "OpenAI" :id :openai :protocol :openai-responses :base-url "https://api.openai.com/v1" :key "OPENAI_API_KEY"}
   {:name "Ollama on this computer" :id :ollama :protocol :openai-chat :base-url "http://localhost:11434/v1" :port 11434}
   {:name "LM Studio on this computer" :id :lm-studio :protocol :openai-chat :base-url "http://localhost:1234/v1" :port 1234}
   {:name "Another service, by its address" :id :other}])

(defn- answers? [port]
  (with-open [socket (Socket.)]
    (try (.connect socket (InetSocketAddress. "localhost" (int port)) 200) true
         (catch java.io.IOException _ false))))

(defn- ask! [question]
  (print question) (flush)
  (or (some-> (read-line) str/trim) (throw (ex-info "Nothing was saved." {}))))

(defn- ask-secret! [question]
  (if-let [console (System/console)]
    (or (some-> (.readPassword console "%s" (object-array [question])) String. str/trim) (throw (ex-info "Nothing was saved." {})))
    (ask! question)))

(defn- choose!
  "Asks until the answer names one of the options, by its number or by a part of
  its text."
  [question options label]
  (let [limit 12
        show! (fn [shown]
                (doseq [[i option] (map-indexed vector (take limit shown))] (println (format "  %2d  %s" (inc i) (label option))))
                (when (> (count shown) limit) (println (str "      and " (- (count shown) limit) " more. Type a part of the name to find one."))))]
    (loop [shown options]
      (show! shown)
      (println)
      (let [answer (ask! question)
            n (parse-long answer)
            found (filter #(str/includes? (str/lower-case (label %)) (str/lower-case answer)) options)
            exact (filter #(= answer (label %)) options)]
        (println)
        (cond (str/blank? answer) (recur shown)
              (and n (<= 1 n (min limit (count shown)))) (nth shown (dec n))
              (seq exact) (first exact)
              (= 1 (count found)) (first found)
              (seq found) (recur found)
              :else (do (println (str "Nothing in the list has " (pr-str answer) "."))
                        (recur options)))))))

(defn- service! []
  (println "Which service has your model?\n")
  (let [{:keys [id] :as service} (choose! "Service: " (remove #(some-> (:port %) answers? not) services) :name)]
    (if (= :other id)
      (assoc service :base-url (ask! "Address of its API, such as https://example.org/v1: "))
      service)))

(defn- key!
  "Adds :api-key-env, or :api-key with what the person typed."
  [{:keys [id key port] :as service} env]
  (cond (and key (not (str/blank? (env key)))) (do (println (str "Using the key in " key ".\n"))
                                                   (assoc service :api-key-env key :api-key (env key)))
        port service
        :else (let [typed (ask-secret! (str "API key" (when (= :other id) ", or Enter if it needs none") " (not shown): "))]
                (println)
                (if (and key (str/blank? typed)) (recur service env) (assoc service :api-key (not-empty typed))))))

(defn- listed
  "The service with its :models. A service without a known protocol gets the first
  one in which it lists them."
  [{:keys [protocol] :as service}]
  (if protocol
    (assoc service :models (provider/newest-models (provider/connect (assoc service :retry-waits []))))
    (try (listed (assoc service :protocol :openai-chat))
         (catch clojure.lang.ExceptionInfo e
           (try (listed (assoc service :protocol :anthropic-messages))
                (catch clojure.lang.ExceptionInfo _ (throw e)))))))

(defn- connected!
  "Asks for a service until it lists its models. Returns it with :models."
  [env]
  (loop []
    (let [[service problem] (try (let [service (listed (key! (service!) env))]
                                   (if (seq (:models service))
                                     [service]
                                     [nil "This service has no model. Add one there first."]))
                                 (catch clojure.lang.ExceptionInfo e
                                   (if (= "Nothing was saved." (ex-message e)) (throw e) [nil (ex-message e)])))]
      (or service (do (println (str problem "\n")) (recur))))))

(defn- write-private!
  "Writes a new file that only this user can read, or fails if there is one."
  [^File file text]
  (let [only-user (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------"))])
        ^Path part (Files/createTempFile (.toPath (.getParentFile file)) ".new-" "" only-user)]
    (try (Files/writeString part text (make-array java.nio.file.OpenOption 0))
         ;; Unlike a move, a link never replaces a file.
         (Files/createLink (.toPath file) part)
         (catch FileAlreadyExistsException _ (throw (ex-info (str file " exists already.") {})))
         (finally (Files/deleteIfExists part)))))

(defn- save! [^File file {:keys [id protocol base-url api-key api-key-env]} model]
  (.mkdirs (.getParentFile (.getAbsoluteFile file)))
  (let [key-file (when (and api-key (not api-key-env)) (str (name id) ".key"))
        profile (cond-> {:protocol protocol :base-url base-url}
                  api-key-env (assoc :api-key-env api-key-env)
                  key-file (assoc :api-key-file key-file))]
    (when key-file
      (let [file (io/file (.getParentFile (.getAbsoluteFile file)) key-file)]
        ;; Of an earlier first start that did not come to its end.
        (io/delete-file file true)
        (write-private! file api-key)))
    (write-private! (.getAbsoluteFile file)
                    (str ";; Settings of Parensail. `parensail --help` explains them.\n"
                         "{:provider " id "\n :model " (pr-str model) "\n :providers {" id " " (pr-str profile) "}\n"
                         " :web true :commands true :agents true}\n"))))

(defn needed?
  "Whether nobody has named a model service yet."
  [path env]
  (and (nil? path) (str/blank? (env "PARENSAIL_CONFIG")) (str/blank? (env "PARENSAIL_BASE_URL"))
       (not (.exists (config/default-file)))))

(defn run! [env]
  (platform/check!)
  (let [file (config/default-file)]
    (println "Parensail works with a model of your choice. It asks for it only this once.\n")
    (let [{:keys [models] :as service} (connected! env)
          _ (println "Which model? The newest are first.\n")
          model (choose! "Model: " models identity)]
      (save! file service model)
      (println (str "Saved in " file ".\n")))))
