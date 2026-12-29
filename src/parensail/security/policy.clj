(ns parensail.security.policy
  "The person's policy is an explicit, trusted Clojure file beside config.edn.
  It gets an action and returns a reason to refuse it, or nil. Run this before
  considering grants. Workspace rules and the worker cannot replace it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.security.programs :as programs]
            [parensail.ui.command-line :as command-line]))

(defn load-trusted
  "Runs a Clojure file of the person in the core. Returns its last value."
  [file]
  ;; Helpers compiled lazily can resolve their vars on the first command.
  ;; Keep this namespace alive for the lifetime of the loaded configuration.
  (binding [*ns* (create-ns (gensym "parensail.policy.user"))]
    (refer-clojure)
    (load-file (str file))))

(defn read-policy [file]
  (let [policy (load-trusted file)]
    (when-not (fn? policy)
      (throw (ex-info "The last value of the policy file must be a function." {})))
    policy))

(defn check! [policy action]
  (when policy
    (let [reason (try (policy action)
                      (catch InterruptedException e (throw e))
                      (catch Exception e (throw (ex-info "Not run. The command policy failed." {:policy true} e))))]
      (when reason (throw (ex-info (str "Not run. " (str/trim (str reason))) {:policy true}))))))

(defn command! [policy cwd [program & args :as argv]]
  (when policy
    (let [shell? (#{"sh" "bash" "zsh" "dash" "fish"} (.getName (io/file program)))
          line (when shell? (some (fn [[flag text]] (when (re-matches #"-[a-zA-Z]*c[a-zA-Z]*" flag) text))
                                  (partition 2 1 args)))]
      (check! policy (merge {:command (or line (command-line/text argv)) :argv argv :cwd cwd}
                            (programs/of-argv argv))))))

(defn operations [policy workspace]
  (when policy
    {"policy/check" {:usage "(policy/check command & args) checks the personal command policy without running anything"
                     :invoke (fn [& args]
                               (when-not (and (seq args) (every? string? args))
                                 (throw (ex-info "Expected a command and string arguments." {})))
                               (command! policy workspace (if (next args) args (command-line/parse (first args))))
                               true)}}))
