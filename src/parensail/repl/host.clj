(ns parensail.repl.host
  (:refer-clojure :exclude [run!])
  (:require [parensail.attachment :as attachment]
            [parensail.home :as home]
            [parensail.process :as process]
            [parensail.repl.wire :as wire]
            [parensail.sandbox :as sandbox])
  (:import [java.io ByteArrayOutputStream Closeable DataInputStream DataOutputStream EOFException]
           [java.util Base64]))

(defrecord Worker [^Process process ^DataOutputStream input ^DataInputStream output operations event! image! scratch]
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
        access (-> (select-keys options [:read-paths :read-only? :executables :home :dirs])
                   (assoc :git (some-> (:git options) deref)))
        proc (try (when scratch (home/link! (:home access) scratch))
                  (process/launch! #(sandbox/launch dir (assoc access :worker-scratch scratch)))
                  (catch Exception e (when scratch (process/clean! scratch)) (throw e)))
        input (DataOutputStream. (.getOutputStream proc))
        worker (->Worker proc input (DataInputStream. (.getInputStream proc)) operations (:event! options) (:image! options) scratch)]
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

(def ^:private image-limit (* 32 1024 1024))

(defn- receive-image!
  "Collects the parts of one image. Answers the worker after the last one."
  [{:keys [input image!]} ^ByteArrayOutputStream parts {:strs [^String data last?]}]
  ;; The worker is untrusted, so bound what it can make this process hold.
  (when (> (+ (.size parts) (count data)) (* 2 image-limit))
    (throw (ex-info "The REPL sent too much image data." {:reset-worker true})))
  (try (.writeBytes parts (.decode (Base64/getDecoder) data))
       (catch RuntimeException e (throw (ex-info "Malformed REPL image." {:reset-worker true} e))))
  (when last?
    (let [bytes (.toByteArray parts)]
      (.reset parts)
      (wire/send! input
                  (try
                    (when-not image! (throw (ex-info "Images cannot be attached here." {})))
                    ["ok" (attachment/placeholder (image! bytes))]
                    (catch clojure.lang.ExceptionInfo e ["error" (ex-message e)]))))))

(defn- exchange [{:keys [input output operations event!] :as worker} kind code on-error]
  (wire/send! input [kind code])
  (loop [parts (ByteArrayOutputStream.)]
    (let [[op payload] (receive output)]
      (case op
        "result" (if (string? payload) payload (throw (ex-info "Malformed REPL result." {})))
        "error" (on-error payload)
        "edit" (do
                 (when (and event! (map? payload))
                   (when-let [edit (edit-event payload)] (event! edit)))
                 (recur parts))
        "image" (do (receive-image! worker parts payload) (recur parts))
        (do (respond input operations op payload) (recur parts))))))

(defn evaluate [worker code]
  (exchange worker "eval" code identity))

(defn run! [worker kind code]
  (exchange worker kind code #(throw (ex-info % {}))))
