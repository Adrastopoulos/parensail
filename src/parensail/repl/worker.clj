(ns parensail.repl.worker
  (:require [clojure.main :as main]
            [clojure.java.shell]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.repl.files :as files]
            [parensail.repl.wire :as wire])
  (:import [java.io DataInputStream DataOutputStream EOFException InputStream
            OutputStream PrintStream StringReader Writer]))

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

(defn- install! [in out operations]
  ;; Only operation names and help cross into the worker, never client objects.
  (let [owner (Thread/currentThread)]
    (doseq [[op doc] operations]
      (let [sym (symbol op)
            short (symbol (namespace sym))
            target (create-ns (symbol (str "parensail.api." short)))]
        (alias short (ns-name target))
        (intern target (with-meta (symbol (name sym)) {:doc doc})
                (fn [& args]
                  (when-not (identical? owner (Thread/currentThread))
                    (throw (ex-info "Call host functions on the REPL thread." {})))
                  (wire/send! out [op (vec args)])
                  (let [[status value] (wire/receive! in)]
                    (if (= status "ok")
                      (walk/keywordize-keys value)
                      (throw (ex-info value {}))))))))))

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
        buffer (StringBuilder.)
        writer (bounded-writer buffer)
        finish! (fn [tag text] (wire/send! out [tag text]) (.setLength buffer 0))]
    (System/setIn (InputStream/nullInputStream))
    (System/setOut sink)
    (System/setErr sink)
    (binding [*ns* (the-ns 'user) *in* (StringReader. "") *out* writer *err* writer
              *print-length* 100 *print-level* 12
              files/*changed!* #(when (identical? owner (Thread/currentThread))
                                  (wire/send! out ["edit" %]))]
      (alias 'file 'parensail.repl.files)
      (alias 'str 'clojure.string)
      (alias 'io 'clojure.java.io)
      (refer 'clojure.java.shell :only '[sh])
      (install! in out (wire/receive! in))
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
                           (finish! "error" (str buffer "Error: " (or (:cause (Throwable->map e)) (str e)))))))
    (shutdown-agents)))
