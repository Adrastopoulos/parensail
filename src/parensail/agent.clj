(ns parensail.agent
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [parensail.proxy :as proxy]))

(def initial-history
  [{:role "system"
    :content (str "You are a terminal coding agent. Use repl for work in the current project. "
                  "It evaluates Clojure forms in order. Definitions survive across cells. "
                  "Use slurp and spit for files, (sh \"git\" \"status\") for commands. "
                  "The worker has no network and can write only in the workspace, excluding .git. "
                  "Inspect before editing and verify changes. Report any failures.")}])

(defn- tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        code (when (= name "repl")
               (try (get (json/read-str arguments :extra-data-fn json/on-extra-throw) "code")
                    (catch Exception _ nil)))]
    {:role "tool" :tool_call_id id
     :content (if (and (string? code) (not (str/blank? code)))
                (evaluate code)
                "Invalid tool call. Use repl with a non-empty code string.")}))

(defn turn [session history prompt]
  (loop [messages (conj history {:role "user" :content prompt}), remaining 32]
    (when (zero? remaining)
      (throw (ex-info "Model call limit reached for this turn." {})))
    (let [{:keys [tool_calls] :as reply} (proxy/complete session messages)
          messages (conj messages reply)]
      (if (seq tool_calls)
        (recur (into messages (map (partial tool-result (:evaluate session))) tool_calls)
               (dec remaining))
        messages))))
