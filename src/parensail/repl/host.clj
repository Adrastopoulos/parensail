(ns parensail.repl.host
  (:refer-clojure :exclude [run!])
  (:require [parensail.repl.wire :as wire]
            [parensail.sandbox :as sandbox])
  (:import [java.io Closeable DataInputStream DataOutputStream EOFException]
           [java.lang ProcessHandle]))

(defrecord Worker [^Process process ^DataOutputStream input ^DataInputStream output operations]
  Closeable
  (close [_]
    (with-open [children (.descendants process)]
      (clojure.core/run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children))))
    (.destroyForcibly process)
    (.close input)
    (.close output)))

(defn start [dir {:keys [operations] :as options}]
  (let [proc (sandbox/launch dir (select-keys options [:read-paths :read-only?]))
        input (DataOutputStream. (.getOutputStream proc))
        worker (->Worker proc input (DataInputStream. (.getInputStream proc)) operations)]
    (try
      (wire/send! input (update-vals (or operations {}) :usage))
      worker
      (catch Exception e (.close worker) (throw e)))))

(defn- receive [output]
  (let [response (future (try (wire/receive! output) (catch EOFException _ ::closed)))
        message (deref response 120000 ::timeout)]
    (case message
      ::timeout (throw (ex-info "REPL timed out. Restarting without previous bindings." {:reset-worker true}))
      ::closed (throw (ex-info "REPL process exited. Restarting without previous bindings." {:reset-worker true}))
      message)))

(defn- respond [input operations op args]
  (try
    (when-not (and (contains? operations op) (vector? args))
      (throw (ex-info "Unavailable host operation." {})))
    (let [value (apply (get-in operations [op :invoke]) args)]
      (wire/send! input ["ok" value]))
    (catch clojure.lang.ExceptionInfo e
      (wire/send! input ["error" (ex-message e)]))
    (catch clojure.lang.ArityException _
      (wire/send! input ["error" (str "Usage: " (get-in operations [op :usage]))]))))

(defn- exchange [{:keys [input output operations]} kind code on-error]
  (wire/send! input [kind code])
  (loop []
    (let [[op payload] (receive output)]
      (case op
        "result" (if (string? payload) payload (throw (ex-info "Malformed REPL result." {})))
        "error" (on-error payload)
        (do (respond input operations op payload) (recur))))))

(defn evaluate [worker code]
  (exchange worker "eval" code identity))

(defn run! [worker kind code]
  (exchange worker kind code #(throw (ex-info % {}))))
