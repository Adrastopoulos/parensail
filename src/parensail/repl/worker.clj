(ns parensail.repl.worker
  (:require [clojure.data.json]
            [clojure.main :as main]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.repl.files :as files]
            [parensail.repl.shell :as shell]
            [parensail.repl.wire :as wire])
  (:import [java.io DataInputStream DataOutputStream EOFException InputStream
            OutputStream PrintStream StringReader Writer]
           [java.util Base64]))

(def ^:private output-limit 16384)

(defn- bounded-writer [^StringBuilder buffer]
  (proxy [Writer] []
    (close [])
    (flush [])
    (write
      ([x] (if (number? x)
             (.write ^Writer this (str (char x)) 0 1)
             (.write ^Writer this x 0 (count x))))
      ([x offset length]
       (let [remaining (- output-limit (.length buffer))]
         (when (pos? remaining)
           (if (string? x)
             (.append buffer ^String x (int offset) (int (+ offset (min length remaining))))
             (.append buffer ^chars x (int offset) (int (min length remaining)))))
         (when (< -1 remaining length) (.append buffer "\n[output truncated]")))))))

(def ^:private local-names
  (into {shell/sh "sh" shell/sh! "sh!"}
        (for [[n v] (ns-publics 'parensail.repl.files) :when (fn? @v)]
          [@v (str "file/" n)])))

(defn- argument
  "What an argument is called on the host. JSON encodes a symbol by its name
  alone and cannot encode a var or function, so (self/doc session/recall) and
  (self/source 'parensail.editor/create) send the qualified name instead."
  [x]
  (cond (symbol? x) (str x)
        (var? x) (str (symbol x))
        (fn? x) (or (::operation (meta x)) (local-names x) x)
        :else x))

(defn- install! [in out operations]
  ;; Only operation names and help cross into the worker, never client objects.
  ;; Each namespace has its offered name, so ns-publics and find-ns can find it.
  (let [owner (Thread/currentThread)
        names (into #{} (map (comp symbol namespace symbol key)) operations)]
    (when-let [taken (some find-ns names)]
      (throw (ex-info (str "Host operations cannot extend namespace " (ns-name taken)) {})))
    (doseq [n names]
      (create-ns n)
      (alias n n))
    (doseq [[op doc] operations]
      (let [sym (symbol op)]
        (intern (symbol (namespace sym)) (with-meta (symbol (name sym)) {:doc doc})
                (with-meta
                  (fn [& args]
                    (when-not (identical? owner (Thread/currentThread))
                      (throw (ex-info "Call host functions on the REPL thread." {})))
                    (wire/send! out [op (mapv argument args)])
                    (let [[status value] (wire/receive! in)]
                      (if (= status "ok")
                        (walk/keywordize-keys value)
                        (throw (ex-info value {})))))
                  {::operation op}))))))

(defn- send-image!
  "Sends a file in parts, because one message has a size limit."
  [in out ^InputStream file]
  (loop [part (.readNBytes file 1500000)]
    (let [more (.readNBytes file 1500000)
          last? (zero? (alength more))]
      (wire/send! out ["image" {:data (.encodeToString (Base64/getEncoder) part) :last? last?}])
      (when-not last? (recur more))))
  (let [[status value] (wire/receive! in)]
    (if (= status "ok") value (throw (ex-info value {})))))

(defn- helpers []
  (str/join "\n" (for [[n v] (sort (ns-publics 'user))
                       :let [{:keys [arglists doc]} (meta v)]
                       :when arglists]
                   (str n " " (pr-str arglists) (when doc (str " " doc))))))

(defn -main [& _]
  (let [in (DataInputStream. System/in)
        out (DataOutputStream. System/out)
        owner (Thread/currentThread)
        sink (PrintStream. (OutputStream/nullOutputStream))
        initialized (Object.)
        operations (wire/receive! in)
        buffer (StringBuilder.)
        writer (bounded-writer buffer)
        finish! (fn [tag text] (wire/send! out [tag text]) (.setLength buffer 0))]
    (System/setIn (InputStream/nullInputStream))
    (System/setOut sink)
    (System/setErr sink)
    (binding [*ns* (the-ns 'user) *in* (StringReader. "") *out* writer *err* writer
              *print-length* 100 *print-level* 12
              shell/*check!* (when (contains? operations "policy/check")
                               (fn [& args] (apply (find-var 'policy/check) args)))
              files/*changed!* #(when (identical? owner (Thread/currentThread))
                                  (wire/send! out ["edit" %]))
              files/*image!* (fn [file]
                               (when-not (identical? owner (Thread/currentThread))
                                 (throw (ex-info "Call file/image on the REPL thread." {})))
                               (send-image! in out file))]
      (alias 'file 'parensail.repl.files)
      (alias 'str 'clojure.string)
      (alias 'io 'clojure.java.io)
      (alias 'sh 'parensail.repl.shell)
      (alias 'json 'clojure.data.json)
      (refer 'parensail.repl.shell :only '[sh sh!])
      (install! in out operations)
      (main/repl :prompt (constantly nil)
                 :read (fn [_ exit] (try (wire/receive! in) (catch EOFException _ exit)))
                 :eval (fn [[kind code]]
                         (let [value (load-string code)]
                           (if (= kind "init") initialized value)))
                 :print (fn [value]
                          (if (identical? initialized value)
                            (finish! "result" (helpers))
                            (do (pr value) (finish! "result" (str buffer)))))
                 :caught (fn [e]
                           (finish! "error" (str buffer (when (re-find #"[^\n]\z" buffer) "\n") "Error: " (or (:cause (Throwable->map e)) (str e)))))))
    (shutdown-agents)))
