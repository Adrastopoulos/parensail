(ns parensail.image.main
  "The live image: the agent loop, the commands and the terminal interface, in a
  process without credentials, network or files. Its functions are ordinary
  vars. The core sends new definitions, and the next call uses them."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.loop :as agent]
            [parensail.ui.client :as client]
            [parensail.ui.console :as console]
            [parensail.protocol.link :as link]
            [parensail.protocol.transfer :as transfer])
  (:import [java.io OutputStream PrintStream]
           [java.lang.management ManagementFactory ThreadMXBean]
           [java.util.concurrent LinkedBlockingQueue]))

(def ^:private value-limit 16000)

;; A new namespace is for a new command or for helper functions.
(def ^:private new-namespace #"parensail\.(?:commands\.[a-z][a-z0-9-]*|live)\.[a-z][a-z0-9-]*")

(defn- target-namespace [name]
  (let [id (symbol (namespace (symbol name)))]
    (or (find-ns id)
        (when (re-matches new-namespace (str id))
          (let [created (create-ns id)]
            (binding [*ns* created]
              (refer 'clojure.core)
              (require '[clojure.string :as str]))
            created))
        (throw (ex-info (str id " is not part of the live image. It runs in the core, which a session cannot change."
                             " Edit the source and use (reload).") {})))))

(defn define!
  "Loads the forms of source in the namespace of name, which they must define."
  [name source]
  (let [target (target-namespace name)
        before (find-var (symbol name))
        existing (some-> before deref)
        assigned? (volatile! (nil? before))]
    (when before (add-watch before ::define (fn [& _] (vreset! assigned? true))))
    (try
      (binding [*ns* target *file* (str "live/" name) *warn-on-reflection* false]
        (load-string source))
      (finally (when before (remove-watch before ::define))))
    (let [defined (find-var (symbol name))]
      (when-not (and @assigned? defined (bound? defined))
        (throw (ex-info (str "The source does not define " name ".") {})))
      (when (and (fn? existing) (not (fn? @defined)))
        (throw (ex-info (str name " must stay a function.") {}))))
    true))

(defn- undefine! [name]
  (let [name (symbol name)]
    (when-let [target (find-ns (symbol (namespace name)))]
      (ns-unmap target (symbol (clojure.core/name name))))
    true))

(defn- evaluate [code]
  (binding [*ns* (the-ns 'parensail.image.main) *print-length* 100 *print-level* 12]
    (let [text (pr-str (load-string code))]
      (if (> (count text) value-limit) (str (subs text 0 value-limit) "\n[output truncated]") text))))

(defn- turn [link params messages prompt]
  ;; Both the transcript and each request begin with a system prompt that the core
  ;; does not have yet, before messages that it has.
  (let [known (into [nil] messages)
        requested (transfer/outlet link :request known)
        transcript (transfer/outlet link :transcript known)
        session (assoc params
                       :complete (fn [tool messages]
                                   (transfer/send! requested (vec messages))
                                   (first (transfer/unpack [(link/call! link :complete tool)])))
                       :evaluate (fn [code title & [wait]] (link/call! link :cell code title wait))
                       :on-request (fn [facts] (link/call! link :on-request (select-keys facts [:start :told])))
                       :compact (fn [] (link/call! link :compact))
                       :checkpoint! (fn [messages]
                                      (transfer/send! transcript (vec messages))
                                      (link/call! link :checkpoint))
                       :steer! (fn [] (console/steer!)))]
    (transfer/send! transcript (vec (agent/run session messages prompt)))
    true))

(defn- boot [definitions]
  ;; Later definitions can use earlier ones.
  (doseq [{:keys [name source]} definitions]
    (try (define! name source)
         (catch InterruptedException e (throw e))
         (catch Throwable e
           (throw (ex-info (str name ": " (or (ex-message (or (ex-cause e) e)) (str e))) {})))))
  true)

(def ^:private spin-nanos 5000000000)

(defn- start-keys!
  "Handles keys in order. Returns a function that tells whether that still works."
  [^LinkedBlockingQueue keys]
  (let [since (atom nil)
        ^ThreadMXBean threads (ManagementFactory/getThreadMXBean)
        thread (Thread. ^Runnable
                #(while true
                   ;; Wait first, then find the function: it can change meanwhile.
                   (let [text (.take keys)]
                     (reset! since (.getCurrentThreadCpuTime threads))
                     (console/input! text)
                     (reset! since nil)))
                        "console-keys")]
    (doto thread (.setDaemon true) .start)
    (fn []
      ;; An editor that is busy with a command makes this thread wait, which is
      ;; fine, and so does a busy computer. A handler that computes for seconds is stuck.
      (let [started @since]
        (and (.isAlive thread)
             (not (and started (> (- (.getThreadCpuTime threads (.threadId thread)) started) spin-nanos))))))))

(defn- compile-error [^Throwable e]
  ;; The compiler wraps the cause with a position in the submitted text.
  (let [{:clojure.error/keys [line]} (ex-data e)
        cause (or (ex-cause e) e)]
    (ex-info (str (or (ex-message cause) (.getSimpleName (class cause))) (when line (str " (line " line ")")))
             {})))

(defn -main [& _]
  (let [in System/in
        out System/out
        ended (promise)
        connection (promise)
        ;; The editor may not be reading. Keys must not hold up other messages.
        keys (LinkedBlockingQueue.)
        keys? (start-keys! keys)]
    ;; Live code can print. Only the link may write to the pipe.
    (System/setOut (PrintStream. (OutputStream/nullOutputStream)))
    (alter-var-root #'*out* (constantly (io/writer (OutputStream/nullOutputStream))))
    (deliver connection
             (link/open in out
                        {:on-close #(deliver ended [%])
                         :updates client/updates
                         :tells {:event (fn [event] (console/event! event))
                                 :changed (fn [] (console/changed!))
                                 :size (fn [size] (console/size! size))
                                 :colors (fn [colors] (console/colors! colors))
                                 :paused (fn [on?] (console/paused! on?))
                                 :attach (fn [images] (swap! client/attachments merge images))
                                 :input (fn [text] (.put keys text))}
                         :calls {:boot boot
                                 :start (fn [options] (console/start! options))
                                 :controls (fn [] (console/usages))
                                 :control (fn [name args] (console/control! name args))
                                 :define (fn [name source]
                                           (try (define! name source)
                                                (console/redefined!)
                                                true
                                                (catch clojure.lang.Compiler$CompilerException e (throw (compile-error e)))))
                                 :undefine (fn [name] (undefine! name) (console/redefined!) true)
                                 :eval (fn [code]
                                         (try (evaluate code)
                                              (catch clojure.lang.Compiler$CompilerException e (throw (compile-error e)))
                                              (catch clojure.lang.ExceptionInfo e (throw e))
                                              (catch Exception e (throw (ex-info (str/trim (str e)) {})))))
                                 :pulse (fn [] true)
                                 :ping (fn [] (and (keys?) (console/alive?)))
                                 :turn (fn [params prompt] (turn @connection params (client/messages) prompt))}}))
    (reset! client/core @connection)
    @ended
    (System/exit 0)))
