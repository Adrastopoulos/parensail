(ns parensail.repl.host
  (:refer-clojure :exclude [run!])
  (:require [parensail.process :as process]
            [parensail.repl.wire :as wire]
            [parensail.sandbox :as sandbox])
  (:import [java.io Closeable DataInputStream DataOutputStream EOFException]))

(defrecord Worker [^Process process ^DataOutputStream input ^DataInputStream output operations event! scratch]
  Closeable
  (close [_]
    (try
      (process/terminate! process)
      (.close input)
      (.close output)
      (finally (when scratch (process/clean! scratch))))))

(defn start [dir {:keys [operations read-only?] :as options}]
  (let [dir (sandbox/workspace dir)
        scratch (when-not read-only? (process/scratch!))
        access (select-keys options [:read-paths :read-only? :executables])
        proc (try (process/launch! #(sandbox/launch dir (assoc access :worker-scratch scratch)))
                  (catch Exception e (when scratch (process/clean! scratch)) (throw e)))
        input (DataOutputStream. (.getOutputStream proc))
        worker (->Worker proc input (DataInputStream. (.getInputStream proc)) operations (:event! options) scratch)]
    (try
      (wire/send! input (update-vals (or operations {}) :usage))
      worker
      (catch Exception e (.close worker) (throw e)))))

(defn- receive [output timeout-ms]
  (let [response (future (try (wire/receive! output) (catch EOFException _ ::closed)))
        message (deref response timeout-ms ::timeout)]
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
      (wire/send! input ["error" (str "Usage: " (get-in operations [op :usage]))]))
    ;; The worker waits for exactly one reply. Without it, the next cell is
    ;; read as the answer to this call.
    (catch RuntimeException e
      (wire/send! input ["error" (str op " failed: " (or (ex-message e) (.getSimpleName (class e))))]))))

(defn- preview [{:strs [line before after removed added old-line]}]
  (when (and (pos-int? line) (nat-int? removed) (nat-int? added)
             (vector? before) (vector? after) (every? string? (concat before after)))
    (cond-> {:line line :removed removed :added added :before before :after after}
      (pos-int? old-line) (assoc :old-line old-line))))

(defn- edit-event [{:strs [path hunks] :as payload}]
  (when (string? path)
    (when-let [first-hunk (preview payload)]
      (let [parts (when (vector? hunks) (mapv preview (take 4 hunks)))]
        (cond-> (assoc first-hunk :type :edit :path path)
          (and (seq parts) (every? some? parts)) (assoc :hunks parts))))))

(defn- exchange [{:keys [input output operations event!]} kind code on-error]
  (wire/send! input [kind code])
  (loop []
    (let [[op payload] (receive output (if (= kind "live") (if (= "define" (first code)) 10000 2000) 120000))]
      (case op
        "result" (if (string? payload) payload (throw (ex-info "Malformed REPL result." {})))
        "error" (on-error payload)
        "edit" (do
                 (when (and event! (map? payload))
                   (when-let [edit (edit-event payload)] (event! edit)))
                 (recur))
        (do (respond input operations op payload) (recur))))))

(defn evaluate [worker code]
  (exchange worker "eval" code identity))

(defn run! [worker kind code]
  (exchange worker kind code #(throw (ex-info % {}))))
