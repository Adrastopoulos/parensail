(ns parensail.session.owner
  "One chat in an independent JVM. Its client writes the request, reads the ID of the
  chat, and answers \"keep\". The ID comes once more when other clients can reach the chat.
  Until \"keep\", the end of the input ends this process. After it, the client has no hold
  on the chat."
  (:require [clojure.data.json :as json]
            [parensail.config :as config]
            [parensail.platform :as platform]
            [parensail.provider.access :as access]
            [parensail.session.host :as host]
            [parensail.workspace.directory :as directory])
  (:import [java.io PrintStream]))

(defn- settings [{:keys [workspace resume file]}]
  (let [env #(System/getenv %)
        location (directory/start (System/getProperty "user.dir") workspace)
        config (config/settings (config/read-config file) {:config file} env)]
    (assoc (merge {:memory true :commands true :agents true} config location)
           :connection (access/connect (merge config location) env)
           :resume resume :configured-executables (:executables config))))

(defn -main [& _]
  (let [^PrintStream client System/out
        kept (promise)
        tell! (fn [^String line] (.println client line) (.flush client))]
    (System/setOut System/err)
    (binding [*out* *err*]
      (platform/leave-terminal!)
      (System/exit
       (try
         (let [request (json/read-str (read-line) :key-fn keyword :extra-data-fn json/on-extra-throw)]
           ;; From the start, because a client can leave while the chat still opens.
           (Thread/startVirtualThread (bound-fn [] (if (= "keep" (read-line)) (deliver kept true) (System/exit 1))))
           (host/serve! (settings request)
                        (fn [id] (tell! id) @kept)
                        (fn [id] (tell! id) (.close client)))
           0)
         (catch Throwable e
           (println "parensail:" (or (ex-message e) (.getSimpleName (class e))))
           1))))))
