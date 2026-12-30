(ns parensail.agent.controls
  "The functions that control the application, such as (app/model \"id\"). The REPL has
  them, and the agent shares the REPL, so a call from there does not show that the
  person wants it. One that widens access, or that replaces or ends the session,
  then needs their key. A command such as /model ID is the person's own, and does not
  go through the REPL."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(defn plain
  "Data as it crosses between the REPL and the application: a keyword arrives as
  its name, except as the key of a map."
  [value]
  (walk/keywordize-keys (json/read-str (json/write-str value))))

(defn usage
  "How code calls the function of a command. args are those of the command line, where a
  word in small letters is a keyword here."
  [name args]
  ;; The bare name of a special form of Clojure cannot be a function.
  (str "(" (when (special-symbol? (symbol name)) "app/") name
       (when args (str " " (str/replace args #"\b[a-z]+\b" ":$0"))) ")"))

(defn- free?
  "Whether a call from the REPL needs no key. Any function that this does not name
  asks. The list is here and not with each function, because the agent can change
  those while they run, and this namespace is part of the core."
  [name [arg]]
  (case name
    ("btw" "cells" "changes" "context" "diff" "effort" "help" "jobs" "mcp" "memory" "model" "models" "open" "recall" "recent"
           "rules" "skills" "sources" "status" "stop" "stop-job" "tools" "trace") true
    ("live" "login" "queue") (nil? arg)
    "permissions" (contains? #{nil "ask" "reset" "forget"} arg)
    "web" (contains? #{nil "off"} arg)
    false))

(def ^:private person-only
  "Functions that no code can call, whoever would allow it."
  {"setup" "Only the person can open the setup, with /setup."})

(defn functions
  "What a worker offers, by name. usages has the help of each function. run! calls
  one in the interface. ask! shows the person a request and returns true for yes."
  [usages {:keys [run! ask!]}]
  (into (sorted-map)
        (for [[name usage] usages]
          [(str "app/" name)
           {:usage usage
            :invoke (fn [& args]
                      (when-let [reason (person-only name)] (throw (ex-info reason {})))
                      (when-not (or (free? name args)
                                    (true? (ask! {:control (str "(" (str/join " " (cons name (map pr-str args))) ")")})))
                        (throw (ex-info "Declined." {})))
                      (run! name (vec args)))}])))
