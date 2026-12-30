(ns parensail.repl.worker
  "Runs forms for the application in one process, so they share every definition.
  Each running form has a lane, which is a thread and the name of its messages."
  (:require [clojure.data.json]
            [clojure.main :as main]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.platform.program :as program]
            [parensail.repl.files :as files]
            [parensail.repl.shell :as shell]
            [parensail.repl.wire :as wire]
            [parensail.workspace.failure :as failure])
  (:import [java.io DataInputStream DataOutputStream EOFException InputStream
            OutputStream PrintStream StringReader Writer]
           [java.util Base64]
           [java.util.concurrent LinkedBlockingQueue]))

(def ^:private ^:dynamic *run*
  "The form that this thread works for: its :lane, and as :state whether it is
  :open?, its unanswered :calls and its :processes. A future inherits it."
  nil)

(defonce ^:private runs (atom #{}))

(defn- send! [out lane tag payload]
  (locking out (wire/send! out [lane tag payload])))

(def ^:private chunk-limit 32768)

(defn- flush-output! [out {:keys [lane ^StringBuilder printed]}]
  (locking printed
    (let [n (.length printed)
          ;; Two parts of one character must travel together.
          n (if (and (pos? n) (Character/isHighSurrogate (.charAt printed (dec n)))) (dec n) n)]
      (when (pos? n)
        (send! out lane "print" (.substring printed 0 n))
        (.delete printed 0 n)))))

(defn- output-writer ^Writer [out {:keys [^StringBuilder printed state] :as run}]
  (let [append! (fn [f]
                  (locking printed
                    ;; A future can outlive its form. Nobody reads what it prints then.
                    (when (:open? @state)
                      (f)
                      (when (> (.length printed) chunk-limit) (flush-output! out run)))))]
    (proxy [Writer] []
      (close [])
      (flush [])
      (write
        ([x] (append! #(if (number? x) (.append printed (char x)) (.append printed (if (string? x) ^String x (String. ^chars x))))))
        ([x offset length]
         (let [text (if (string? x) (subs x offset (+ offset length)) (String. ^chars x (int offset) (int length)))]
           (doseq [from (range 0 length chunk-limit)]
             (append! #(.append printed ^String (subs text from (min length (+ from chunk-limit))))))))))))

(defn- show-progress!
  "Sends what running forms have printed, so that the application can show it."
  [out]
  (doto (Thread. ^Runnable #(while true
                              (Thread/sleep 100)
                              (doseq [run @runs] (flush-output! out run)))
                 "repl-progress")
    (.setDaemon true) .start))

(def ^:private local-names
  (into {shell/sh "sh" shell/sh! "sh!"}
        (for [[n v] (ns-publics 'parensail.repl.files) :when (fn? @v)]
          [@v (str "file/" n)])))

(defn- argument
  "What an argument is called on the host. JSON encodes a symbol by its name
  alone and cannot encode a var or function, so (self/doc session/recall) and
  (self/source 'parensail.ui.editor/create) send the qualified name instead."
  [x]
  (cond (symbol? x) (str x)
        (var? x) (str (symbol x))
        (fn? x) (or (::operation (meta x)) (local-names x) x)
        :else x))

(defn- ended [] (ex-info "The form that this belongs to has ended or was stopped." {}))

(defn- request!
  "Asks the application, from any thread of a form, and waits for the answer.
  send receives the ID of the request."
  [send]
  (let [{:keys [state]} (or *run* (throw (ex-info "Call host functions from a form in the REPL." {})))
        id (str (random-uuid))
        answer (promise)]
    (locking state
      (when-not (:open? @state) (throw (ended)))
      (swap! state assoc-in [:calls id] answer))
    (send id)
    (let [[status value] @answer]
      (if (= "ok" status) value (throw (ex-info value {}))))))

(defn- start-process! [^ProcessBuilder builder]
  (if-let [{:keys [state]} *run*]
    (locking state
      (when-not (:open? @state) (throw (ended)))
      (let [process (program/converse! builder)]
        (swap! state update :processes (fn [known] (conj (into #{} (filter #(.isAlive ^Process %)) known) process)))
        process))
    (program/converse! builder)))

(defn- go-on! []
  (when (Thread/interrupted) (throw (InterruptedException.)))
  ;; A stop interrupts only the thread of the form, not its futures.
  (when-let [{:keys [state]} *run*] (when (:stopped? @state) (throw (ended)))))

(defn- close-run!
  "After this, the threads that a form left behind can neither ask nor print."
  [{:keys [state] :as run}]
  (let [[{:keys [calls]}] (locking state (swap-vals! state assoc :open? false :calls {}))]
    (swap! runs disj run)
    (doseq [answer (vals calls)] (deliver answer ["error" (ex-message (ended))]))))

(defn- others
  "The process IDs that belong to other forms, which a stop must not end."
  [run]
  (vec (for [{:keys [state]} (disj @runs run)
             ^Process process (:processes @state) :when (.isAlive process)]
         (.pid process))))

(defn- returned!
  "Remembers the last command of a form, and all that failed. A command that failed
  and printed nothing is an answer, and so is a search without a match at the end of a line."
  [{:keys [exit out err] :as result} args]
  (when-let [{:keys [state]} *run*]
    (let [failed? (not (or (= 0 exit) (and (empty? out) (empty? err)) (failure/answers-no? (take-while string? args) result)))]
      (swap! state #(cond-> (assoc % :last-failed (when failed? result)) failed? (update :failures (fnil conj []) result))))))

(defn- unhandled
  "The failed command that a form did not deal with: the value passes its result on,
  or there is no value, only output, after it. Any other value is an answer of the
  form itself. The first command that failed is the reason for the others."
  [{:keys [last-failed failures]} value]
  (let [value (if (and (var? value) (bound? value)) @value value)
        from? (fn [x {:keys [exit out err] :as failure}]
                (or (identical? x failure)
                    (and (map? x) (= exit (:exit x)))
                    (and (string? x) (seq x) (or (= x out) (= x err)))))
        found (if (nil? value)
                last-failed
                (some (fn [failure] (when (some #(from? % failure) (cons value (cond (map? value) (take 100 (vals value))
                                                                                     (sequential? value) (take 100 value))))
                                      failure))
                      (rseq (or failures []))))]
    (when found
      (let [failed (conj (into [] (take-while #(not (identical? found %))) failures) found)]
        {:exit (:exit (first failed)) :cause (failure/causes (map failure/cause failed))}))))

(defn- host-function [out op view?]
  (with-meta
    (fn [& args]
      (let [value (walk/keywordize-keys
                   (request! #(send! out (:lane *run*) "call" {:id % :op op :args (mapv argument args)})))]
        (when (#{"host/run" "project/run"} op) (returned! value args))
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

(defn- extend!
  "Adds host functions of an updated application. A name that the session uses for
  a namespace of its own stays with the session."
  [out operations]
  (doseq [[op doc] operations]
    (let [sym (symbol op)
          id (symbol (namespace sym))
          known (find-ns id)]
      (when (or (nil? known) (some #(::operation (meta @%)) (filter bound? (vals (ns-publics known)))))
        (create-ns id)
        (when-not known (binding [*ns* (the-ns 'user)] (alias id id)))
        (intern id (with-meta (symbol (name sym)) {:doc doc}) (host-function out op false))))))

(defn- send-image!
  "Sends a file in parts, because one message has a size limit."
  [out ^InputStream file]
  (request!
   (fn [id]
     (loop [part (.readNBytes file 1500000)]
       (let [more (.readNBytes file 1500000)
             last? (zero? (alength more))]
         (send! out (:lane *run*) "image" {:id id :data (.encodeToString (Base64/getEncoder) part) :last? last?})
         (when-not last? (recur more)))))))

(defn- helpers []
  (str/join "\n" (for [[n v] (sort (ns-publics 'user))
                       :let [{:keys [arglists doc]} (meta v)]
                       :when arglists]
                   (str n " " (pr-str arglists) (when doc (str " " doc))))))

(def ^:private problem-limit 8192)

(defn- clipped
  "The start and the end of a long explanation."
  [text]
  (let [half (quot problem-limit 2)]
    (if (> (count text) problem-limit) (str (subs text 0 half) "\n[…]\n" (subs text (- (count text) half))) text)))

(defn- failure
  "What the application gets when a form throws e. The message of an ex-info is
  for the reader. Clojure explains any other error and tells where it happened."
  [e]
  (let [{:keys [data] :as thrown} (Throwable->map e)
        {:clojure.error/keys [phase class cause] :as triage} (main/ex-triage thrown)
        explained (str/trimr (main/ex-str triage))
        ;; Of a command that ended the form. Other code can use these keys as well.
        {:keys [exit output]} (when (and (int? (:exit data)) (string? (:output data))) data)]
    {:problem (clipped (if (and cause (= :execution phase) (= `clojure.lang.ExceptionInfo class)) (str "Error: " cause) explained))
     :cause (clipped (or output cause explained))
     :exit exit}))

(defn- evaluate! [out operations {:keys [lane] :as run} [kind code]]
  (case kind
    "install" (do (offer! out code) ["result" nil])
    "extend" (do (extend! out code) ["result" nil])
    (let [writer (output-writer out run)]
      (binding [*out* writer *err* writer *in* (StringReader. "")
                *print-length* 100 *print-level* 12
                shell/*start!* start-process!
                shell/*go-on!* go-on!
                shell/*returned!* returned!
                shell/*check!* (when (contains? operations "policy/check")
                                 (fn [& args] (apply (find-var 'policy/check) args)))
                files/*changed!* (fn [change] (when (:open? @(:state run)) (send! out lane "edit" change)))
                files/*image!* (fn [file] (send-image! out file))]
        (let [value (load-string code)
              view (::view (meta value))]
          (set! *3 *2) (set! *2 *1) (set! *1 value)
          (cond
            (= kind "init") ["result" (helpers)]
            ;; The prompt shows such a value as a list or a table. The agent reads data.
            (and view (str/starts-with? lane "person")) ["view" [view value]]
            :else (do (pr value)
                      (when-let [failure (unhandled @(:state run) value)] (send! out lane "unhandled" failure))
                      ["result" nil])))))))

(defn- after-failures
  "The failure of a form, of which the first command that failed is the reason."
  [{:keys [failures]} {:keys [cause] :as thrown}]
  (if-let [{:keys [exit]} (first failures)]
    (assoc thrown :exit exit :cause (failure/causes (conj (mapv failure/cause failures) cause)))
    thrown))

(defn- run-form! [out operations lane form]
  (let [run {:lane lane :printed (StringBuilder.) :state (atom {:open? true :calls {} :processes #{}})}]
    (swap! runs conj run)
    (let [[tag payload] (binding [*run* run]
                          (try (evaluate! out operations run form)
                               (catch Throwable e
                                 (set! *e e)
                                 ["error" (after-failures @(:state run) (failure e))])))]
      (close-run! run)
      (flush-output! out run)
      ;; A value for the prompt can be too large to send.
      (try (send! out lane tag payload)
           (catch clojure.lang.ExceptionInfo e (send! out lane "error" (failure e)))))))

(defn- serve!
  "Evaluates the messages of one lane on this thread, one at a time."
  [out operations {:keys [id ^LinkedBlockingQueue queue]}]
  (main/with-bindings
    (in-ns 'user)
    (loop []
      (let [[kind :as message] (try (.take queue) (catch InterruptedException _ nil))]
        (case kind
          nil nil
          ;; Its form has ended, and so has the use of its interrupt.
          "stop" (do (Thread/interrupted) (send! out id "stopped" (others nil)))
          (run-form! out operations id message))
        (recur)))))

(defn- open-lane! [out operations id]
  (let [lane {:id id :queue (LinkedBlockingQueue.)}
        run (fn []
              (try (serve! out operations lane)
                   ;; Without an answer the application would wait for ever. It can see the end of the process.
                   (catch Throwable _ (.halt (Runtime/getRuntime) 70))))]
    (assoc lane :thread (doto (Thread. (.getThreadGroup (Thread/currentThread)) ^Runnable run (str "repl-" id))
                          (.setContextClassLoader (clojure.lang.DynamicClassLoader. (.getContextClassLoader (Thread/currentThread))))
                          (.setDaemon true) .start))))

(defn- answer! [lane {:strs [id status value]}]
  (doseq [{:keys [state] :as run} @runs :when (= lane (:lane run))]
    (when-let [answer (get-in @state [:calls id])]
      (swap! state update :calls dissoc id)
      (deliver answer [status value]))))

(defn- stop! [out {:keys [id ^Thread thread ^LinkedBlockingQueue queue]}]
  (let [run (first (filter #(= id (:lane %)) @runs))]
    (when run
      (swap! (:state run) assoc :stopped? true)
      (close-run! run))
    ;; Interrupt first. After the lane has read this message, no interrupt can
    ;; still arrive and end the next form.
    (.interrupt thread)
    (send! out id "stopping" (others run))
    (.put queue ["stop"])))

(defn -main [& _]
  (let [in (DataInputStream. System/in)
        out (DataOutputStream. System/out)
        sink (PrintStream. (OutputStream/nullOutputStream))
        operations (wire/receive! in)]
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
    (show-progress! out)
    (try
      (loop [lanes {}]
        (let [[id kind payload] (wire/receive! in)
              lanes (if (lanes id) lanes (assoc lanes id (open-lane! out operations id)))
              {:keys [^LinkedBlockingQueue queue] :as lane} (lanes id)]
          (case kind
            "answer" (answer! id payload)
            "stop" (stop! out lane)
            (.put queue [kind payload]))
          (recur lanes)))
      (catch EOFException _))
    (shutdown-agents)))
