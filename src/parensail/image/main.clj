(ns parensail.image.main
  "The live image: the agent loop, the commands and the terminal interface, in a
  process without credentials, network or files. Its functions are ordinary
  vars. The core sends new definitions, and the next call uses them."
  (:require [clojure.string :as str]
            [parensail.agent.loop :as agent]
            [parensail.ui.client :as client]
            [parensail.ui.console :as console]
            [parensail.image.pulse :as pulse]
            [parensail.protocol.link :as link]
            [parensail.protocol.transfer :as transfer])
  (:import [java.util.concurrent LinkedBlockingQueue]))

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

(defn- ask!
  "Calls the core for the turn, which has got further with the answer."
  [link op & args]
  (try (apply link/call! link op args)
       (finally (pulse/stage!))))

(defn- turn [link params messages prompt]
  ;; Both the transcript and each request begin with a system prompt that the core
  ;; does not have yet, before messages that it has.
  (let [known (into [nil] messages)
        requested (transfer/outlet link :request known)
        transcript (transfer/outlet link :transcript known)
        session (assoc params
                       :complete (fn [tool messages]
                                   (transfer/send! requested (vec messages))
                                   (first (transfer/unpack [(ask! link :complete tool)])))
                       :evaluate (fn [code title & [wait]] (ask! link :cell code title wait))
                       :on-request (fn [facts] (ask! link :on-request (select-keys facts [:start :told])))
                       :compact (fn [] (ask! link :compact))
                       :checkpoint! (fn [messages]
                                      (transfer/send! transcript (vec messages))
                                      (ask! link :checkpoint))
                       :steer! (fn [] (console/steer!)))]
    (transfer/send! transcript (vec (agent/run session messages prompt)))
    true))

(defn- boot [definitions]
  ;; Later definitions can use earlier ones.
  (doseq [[n {:keys [name source]}] (map-indexed vector definitions)]
    (pulse/stage! (str "change " (inc n) " of " (count definitions) ", " name))
    (try (define! name source)
         (catch InterruptedException e (throw e))
         (catch Throwable e
           (throw (ex-info (str name ": " (or (ex-message (or (ex-cause e) e)) (str e))) {})))))
  true)

(defn- start-keys!
  "Handles keys in order, on a thread of their own. The editor may not be reading, and
  keys must not hold up other messages. A promise among them is delivered in its turn."
  [^LinkedBlockingQueue keys]
  (doto (Thread. ^Runnable
         #(while true
            ;; Wait first, then find the function: it can change meanwhile.
            (let [text (.take keys)]
              (try (if (string? text) (pulse/work (fn [] (console/input! text))) (deliver text true))
                   (catch Throwable e (pulse/defect! e)))))
                 "console-keys")
    (.setDaemon true) .start))

(defn- compile-error [^Throwable e]
  ;; The compiler wraps the cause with a position in the submitted text.
  (let [{:clojure.error/keys [line]} (ex-data e)
        cause (or (ex-cause e) e)]
    (ex-info (str (or (ex-message cause) (.getSimpleName (class cause))) (when line (str " (line " line ")")))
             {})))

(defn operations
  "What the core can call and tell on this link."
  [link]
  (let [keys (LinkedBlockingQueue.)
        work (fn [f] (fn [& args] (pulse/work #(apply f args))))]
    (start-keys! keys)
    (reset! client/core link)
    {:updates client/updates
     ;; An error here would close the link, and nobody would hear why.
     :tells (update-vals
             {:event (fn [event] (console/event! event))
              :changed (fn [] (console/changed!))
              :size (fn [size] (console/size! size))
              :colors (fn [colors] (console/colors! colors))
              :paused (fn [on?] (console/paused! on?))
              :attach (fn [images] (swap! client/attachments merge images))
              :input (fn [text] (.put keys text))}
             (fn [f] (fn [& args] (try (apply f args) (catch Throwable e (pulse/defect! e))))))
     :calls {:boot (work boot)
             :start (work (fn [options]
                            (console/start! options)
                            (pulse/stage! "interface open")
                            (pulse/drawing! #(console/alive?))))
             :rests? (fn []
                       ;; First the keys that have arrived, then a frame with the draft.
                       (let [handled (promise)]
                         (.put keys handled)
                         @handled
                         (and (console/rests?) (console/alive?))))
             :desktop (work console/desktop!)
             :controls (fn [] (console/usages))
             :control (fn [name args] (console/control! name args))
             :define (work (fn [name source]
                             (try (define! name source)
                                  (console/redefined!)
                                  true
                                  (catch clojure.lang.Compiler$CompilerException e (throw (compile-error e))))))
             :undefine (work (fn [name] (undefine! name) (console/redefined!) true))
             :eval (fn [code]
                     (try (evaluate code)
                          (catch clojure.lang.Compiler$CompilerException e (throw (compile-error e)))
                          (catch clojure.lang.ExceptionInfo e (throw e))
                          (catch Exception e (throw (ex-info (str/trim (str e)) {})))))
             :turn (work (fn [params prompt] (turn link params (client/messages) prompt)))}}))
