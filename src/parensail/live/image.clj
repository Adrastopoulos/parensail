(ns parensail.live.image
  "Runs in a separate, read-only worker without broker operations. Definitions
  and their calls never execute in the process that owns credentials or the UI."
  (:require [clojure.walk :as walk]
            [parensail.views])
  (:import [java.io PushbackReader StringReader]))

(defn- install! [qualified source]
  (let [target (symbol qualified)
        ns-id (symbol (namespace target))
        ns (or (find-ns ns-id) (create-ns ns-id))]
    (binding [*ns* ns *read-eval* false]
      (when (and (= ns-id 'live) (not (contains? (ns-aliases ns) 'str)))
        (refer 'clojure.core)
        (alias 'str 'clojure.string))
      (with-open [in (PushbackReader. (StringReader. source))]
        (let [form (read in)]
          (when-not (and (list? form) (#{'defn 'defn-} (first form))
                         (= (symbol (name target)) (second form)) (= ::end (read in false ::end)))
            (throw (ex-info (str "Supply one (defn " (name target) " ...) form.") {})))
          (eval form))))))

(defn perform [[op target args]]
  (case op
    "define" (do (install! target args) "defined")
    "call" (let [f (find-var (symbol target))
                 value (apply f (walk/keywordize-keys args))]
             (when-not (and (string? value) (<= (count value) 16384))
               (throw (ex-info "A live function must return a string of at most 16384 characters." {})))
             value)))
