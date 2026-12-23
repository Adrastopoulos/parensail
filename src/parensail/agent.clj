(ns parensail.agent
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.provider :as provider]))

(defn initial-history [{:keys [workspace operations read-only? helpers]}]
  [{:role "system"
    :content (str (slurp (io/resource "parensail/system.md"))
                  "\nWorkspace: " (pr-str workspace) ". "
                  (if read-only? "Read-only review; do not edit files."
                      "You can write within this workspace except .git.")
                  " The sandbox has no direct network access."
                  (when (seq operations)
                    (str "\nAvailable REPL functions (host actions require approval):\n"
                         (str/join "\n" (map :usage (vals operations)))))
                  (when (seq helpers) (str "\nUser-defined REPL functions:\n" helpers)))}])

(defn- tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        code (when (= name "repl")
               (try (get (json/read-str arguments :extra-data-fn json/on-extra-throw) "code")
                    (catch Exception _ nil)))]
    {:role "tool" :tool_call_id id
     :content (if (and (string? code) (not (str/blank? code)))
                (evaluate code)
                "Invalid tool call. Use repl with a non-empty code string.")}))

(defn- complete [{:keys [on-request on-model-error] :as session} messages]
  (when on-request (on-request))
  (try
    (provider/complete session messages)
    (catch InterruptedException e
      (if-let [stop (:on-stop session)] (do (stop) nil) (throw e)))
    (catch clojure.lang.ExceptionInfo e
      (if on-model-error
        (do (on-model-error (ex-message e)) nil)
        (throw e)))))

(defn turn [session history prompt]
  (loop [messages (conj history {:role "user" :content prompt}), remaining (or (:turn-limit session) 32)]
    (when (zero? remaining)
      (throw (ex-info "Model call limit reached for this turn." {})))
    (if-let [{:keys [tool_calls] :as reply} (complete session messages)]
      (let [messages (conj messages reply)]
        (if (seq tool_calls)
          (recur (into messages (map (partial tool-result (:evaluate session))) tool_calls)
                 (dec remaining))
          messages))
      ;; Only commit the prompt once a tool round has completed.
      (if (= "tool" (:role (peek messages))) messages history))))
