(ns parensail.main
  (:require [clojure.string :as str]
            [parensail.agent :as agent]
            [parensail.proxy :as proxy]
            [parensail.repl :as repl]))

(def ^:private usage
  "Usage: parensail [--model ID] [--effort LEVEL] [--yes] [PROMPT]
       parensail --models

Without PROMPT, open a session. Commands: /models, /model ID, /repl FORM, /quit.
--yes approves all model-generated Clojure code in the workspace without asking.

CLIPROXYAPI_BASE_URL   Gateway root or /v1 URL (default http://127.0.0.1:8317)
CLIPROXYAPI_API_KEY    Gateway credential, if required
PARENSAIL_MODEL        Default model ID")

(defn- parse [args]
  (loop [[arg value & more :as args] args, opts {:model (System/getenv "PARENSAIL_MODEL")}]
    (case arg
      nil opts
      ("--help" "-h") {:action :help}
      "--models" {:action :models}
      "--yes" (recur (next args) (assoc opts :yes true))
      ("--model" "--effort")
      (do (when (or (str/blank? value) (str/starts-with? value "-"))
            (throw (ex-info (str "Expected a value after " arg) {})))
          (recur more (assoc opts (if (= arg "--model") :model :effort) value)))
      (if (str/starts-with? arg "-")
        (throw (ex-info (str "Unknown option: " arg) {}))
        (assoc opts :prompt (str/join " " args))))))

(defn- display [text]
  (str/replace text #"[\p{Cntrl}&&[^\n\t]]|[\u0080-\u009f]" "�"))

(defn- ask [prompt]
  (binding [*out* *err*] (print prompt) (flush))
  (read-line))

(defn- evaluate [worker yes code]
  (binding [*out* *err*] (println "\nrepl>" (display code)))
  (if (or yes (= "y" (ask "Run this code? [y/N] ")))
    (let [result (repl/evaluate worker code)]
      (binding [*out* *err*] (println (display result)))
      result)
    (throw (ex-info "Execution declined." {:declined true}))))

(defn- list-models [connection]
  (doseq [model (proxy/models connection)] (println (display model))))

(defn- chat [{:keys [connection model prompt yes] :as opts}]
  (when (str/blank? model)
    (throw (ex-info "Select --model ID or set PARENSAIL_MODEL. Use --models to list IDs." {})))
  (with-open [worker (repl/start (System/getProperty "parensail.workspace" "."))]
    (let [session (assoc opts :evaluate (partial evaluate worker yes)
                              :emit #(do (print (display %)) (flush)))]
      (loop [history agent/initial-history, model model]
        (let [input (or prompt (ask (str (display model) "> ")))]
          (cond
            (or (nil? input) (and (not prompt) (= input "/quit"))) nil
            (str/blank? input) (when-not prompt (recur history model))
            (and (not prompt) (= input "/models"))
            (do (list-models connection) (recur history model))
            (and (not prompt) (re-matches #"/model \S+" input))
            (recur history (subs input 7))
            (and (not prompt) (str/starts-with? input "/repl "))
            (do (println (display (repl/evaluate worker (subs input 6)))) (recur history model))
            :else
            (let [next-history (try
                                 (agent/turn (assoc session :model model) history input)
                                 (catch clojure.lang.ExceptionInfo ex
                                   (if (and (not prompt) (:declined (ex-data ex)))
                                     (do (println (ex-message ex)) history)
                                     (throw ex))))]
              (println)
              (when-not prompt (recur next-history model)))))))))

(defn -main [& args]
  (try
    (let [{:keys [action] :as opts} (parse args)]
      (if (= :help action)
        (println usage)
        (let [connection (proxy/connect (or (System/getenv "CLIPROXYAPI_BASE_URL")
                                            "http://127.0.0.1:8317")
                                        (System/getenv "CLIPROXYAPI_API_KEY"))]
          (if (= :models action)
            (list-models connection)
            (chat (assoc opts :connection connection))))))
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (display (or (ex-message e) (.getSimpleName (class e))))))
      (System/exit 1))
    (finally (shutdown-agents))))
