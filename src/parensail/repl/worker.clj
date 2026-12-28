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
           [java.util Base64]
           [java.util.concurrent LinkedBlockingQueue]))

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

(def ^:private ^:dynamic *lane*
  "The evaluation that this thread runs: its :id, the :queue of its messages and
  its :owner thread. The agent and the person each have one, in one process, so
  they share every definition and neither waits for the other."
  nil)

(defn- own-lane [problem]
  ;; A future inherits the binding, but only the owner can wait for a reply.
  (let [{:keys [owner] :as lane} *lane*]
    (when-not (and owner (identical? owner (Thread/currentThread)))
      (throw (ex-info problem {})))
    lane))

(defn- send! [out {:keys [id]} tag payload]
  (locking out (wire/send! out [id tag payload])))

(defn- reply! [{:keys [^LinkedBlockingQueue queue]}]
  (let [[status value] (.take queue)]
    (if (= status "ok") value (throw (ex-info value {})))))

(defn- host-function [out op view?]
  (with-meta
    (fn [& args]
      (let [lane (own-lane "Call host functions on the REPL thread.")
            _ (send! out lane op (mapv argument args))
            value (walk/keywordize-keys (reply! lane))]
        (if (and view? (instance? clojure.lang.IObj value))
          (vary-meta value assoc ::view op)
          value)))
    {::operation op}))

(defn- offer!
  "Adds the functions that control the application. Each is in the namespace app,
  and under its bare name in user, where a definition of the session wins."
  [out functions]
  (let [user (the-ns 'user)]
    (create-ns 'app)
    (binding [*ns* user] (alias 'app 'app))
    (doseq [[op doc] functions]
      (let [id (with-meta (symbol (name (symbol op))) {:doc doc})
            f (host-function out op true)
            shown (ns-resolve user id)]
        (intern 'app id f)
        (when (or (nil? shown) (::operation (meta @shown))) (intern user id f))))))

(defn- install! [out operations]
  ;; Only operation names and help cross into the worker, never client objects.
  ;; Each namespace has its offered name, so ns-publics and find-ns can find it.
  (let [names (into #{} (map (comp symbol namespace symbol key)) operations)]
    (when-let [taken (some find-ns names)]
      (throw (ex-info (str "Host operations cannot extend namespace " (ns-name taken)) {})))
    (doseq [n names]
      (create-ns n)
      (alias n n))
    (doseq [[op doc] operations]
      (let [sym (symbol op)]
        (intern (symbol (namespace sym)) (with-meta (symbol (name sym)) {:doc doc})
                (host-function out op false))))))

(defn- send-image!
  "Sends a file in parts, because one message has a size limit."
  [out ^InputStream file]
  (let [lane (own-lane "Call file/image on the REPL thread.")]
    (loop [part (.readNBytes file 1500000)]
      (let [more (.readNBytes file 1500000)
            last? (zero? (alength more))]
        (send! out lane "image" {:data (.encodeToString (Base64/getEncoder) part) :last? last?})
        (when-not last? (recur more))))
    (reply! lane)))

(defn- helpers []
  (str/join "\n" (for [[n v] (sort (ns-publics 'user))
                       :let [{:keys [arglists doc]} (meta v)]
                       :when arglists]
                   (str n " " (pr-str arglists) (when doc (str " " doc))))))

(defn- serve!
  "Evaluates the messages of one lane on this thread, until the process ends."
  [out operations {:keys [^LinkedBlockingQueue queue] :as lane}]
  (let [owner (Thread/currentThread)
        lane (assoc lane :owner owner)
        initialized (Object.)
        buffer (StringBuilder.)
        writer (bounded-writer buffer)
        finish! (fn [tag text] (send! out lane tag text) (.setLength buffer 0))]
    (binding [*lane* lane
              *ns* (the-ns 'user) *in* (StringReader. "") *out* writer *err* writer
              *print-length* 100 *print-level* 12
              shell/*check!* (when (contains? operations "policy/check")
                               (fn [& args] (apply (find-var 'policy/check) args)))
              files/*changed!* #(when (identical? owner (Thread/currentThread))
                                  (send! out lane "edit" %))
              files/*image!* (fn [file] (send-image! out file))]
      (main/repl :prompt (constantly nil)
                 :read (fn [_ _] (.take queue))
                 :eval (fn [[kind code]]
                         (if (= kind "install")
                           (do (offer! out code) initialized)
                           (let [value (load-string code)]
                             (if (= kind "init") initialized value))))
                 :print (fn [value]
                          (let [view (::view (meta value))]
                            (cond
                              (identical? initialized value) (finish! "result" (helpers))
                              ;; The prompt shows such a value as a list or a table. The agent reads data.
                              (and view (= "person" (:id lane))) (finish! "view" [view value (str buffer)])
                              :else (do (pr value) (finish! "result" (str buffer))))))
                 :caught (fn [e]
                           (finish! "error" (str buffer (when (re-find #"[^\n]\z" buffer) "\n") "Error: " (or (:cause (Throwable->map e)) (str e)))))))))

(defn -main [& _]
  (let [in (DataInputStream. System/in)
        out (DataOutputStream. System/out)
        sink (PrintStream. (OutputStream/nullOutputStream))
        operations (wire/receive! in)
        queues {"agent" (LinkedBlockingQueue.) "person" (LinkedBlockingQueue.)}]
    (System/setIn (InputStream/nullInputStream))
    (System/setOut sink)
    (System/setErr sink)
    (binding [*ns* (the-ns 'user)]
      (alias 'file 'parensail.repl.files)
      (alias 'str 'clojure.string)
      (alias 'io 'clojure.java.io)
      (alias 'sh 'parensail.repl.shell)
      (alias 'json 'clojure.data.json)
      (refer 'parensail.repl.shell :only '[sh sh!])
      (install! out operations))
    (doseq [[id queue] queues]
      (doto (Thread. ^Runnable #(serve! out operations {:id id :queue queue}) (str "repl-" id))
        (.setDaemon true)
        .start))
    (try
      (loop []
        (let [[id kind payload] (wire/receive! in)]
          (.put ^LinkedBlockingQueue (queues id) [kind payload])
          (recur)))
      (catch EOFException _))
    (shutdown-agents)))
