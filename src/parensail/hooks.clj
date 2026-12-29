(ns parensail.hooks
  "Functions of the person that take part in the work of a chat. They come from
  one trusted Clojure file, which only config.edn can name, and run in the core.
  A hook that guards a call refuses it when the hook fails. An error in any other
  hook changes nothing except that the person hears of it."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.security.policy :as policy])
  (:import [java.io File]))

(def limits
  "How long hooks can take, in milliseconds: those that a call or a request waits
  for, and those that run beside the chat."
  {:waiting 10000 :beside 600000})

(def ^:private taken
  "Namespaces of the REPL that are not free for the person's functions."
  #{"agent" "app" "clojure" "code" "file" "git" "host" "io" "job" "json" "mcp" "memory" "peer" "policy" "project" "repl" "rule"
    "runtime" "self" "session" "sh" "skill" "str" "user" "web"})

(defn- check! [ok? & text]
  (when-not ok? (throw (ex-info (str "The hooks file is not valid. " (str/join text)) {}))))

(defn- checked [{:keys [timers functions] :as hooks}]
  (check! (map? hooks) "Its last value must be a map.")
  (doseq [[k v] (dissoc hooks :timers :functions)]
    (check! (#{:session-start :before-call :after-call :before-request} k) "Unknown key: " (pr-str k) ".")
    (check! (fn? v) (pr-str k) " must be a function."))
  (check! (and (or (nil? timers) (map? timers)) (or (nil? functions) (map? functions))) ":timers and :functions must be maps.")
  (doseq [[name {:keys [every run]}] timers]
    (check! (and (string? name) (number? every) (<= 1 every) (fn? run))
            "A timer needs a name as text, :every in seconds from 1, and the function :run. See " (pr-str name) "."))
  (doseq [[name {:keys [usage invoke]}] functions
          :let [[_ space] (when (string? name) (re-matches #"([a-z][a-z0-9-]*)/[a-z][a-z0-9-]*[!?]?" name))]]
    (check! (and space (not (taken space))) "Name a function \"space/name\", in a space that Parensail does not use. See " (pr-str name) ".")
    (check! (and (string? usage) (fn? invoke)) "A function needs :usage as text and the function :invoke. See " (pr-str name) "."))
  hooks)

(defn read-hooks
  "Runs the hooks file and returns its map."
  [^File file]
  (checked (try (policy/load-trusted file)
                (catch Exception e
                  (throw (ex-info (str "The hooks file does not load: " (ex-message (or (ex-cause e) e))) {} e))))))

(defn listing
  "What is active, by name."
  [{:keys [timers functions] :as hooks}]
  (vec (concat (sort (map name (keys (dissoc hooks :timers :functions)))) (map #(str "timer " %) (sort (keys timers))) (sort (keys functions)))))

;; Running

(defn- run-limited
  "Calls f on a thread of its own for at most ms. Returns its :value or the :error.
  A function that goes on after its interrupt is left behind as :thread. A platform
  thread, because a loop without a pause would take a carrier of all virtual ones."
  [ms f]
  (let [outcome (promise)
        thread (doto (Thread. ^Runnable #(deliver outcome (try {:value (f)} (catch Throwable e {:error e}))) "hook") (.setDaemon true) .start)]
    (try
      (or (deref outcome ms nil)
          (do (.interrupt thread)
              {:error (ex-info (str "It did not end in " (quot ms 1000) " s.") {}) :thread thread}))
      (catch InterruptedException e (.interrupt thread) (throw e)))))

(defn- explain [^Throwable e] (or (ex-message e) (.getSimpleName (class e))))

(defn open
  "What the hooks of one session need: the :hooks, the :context that each gets, and
  notice!, which shows a line to the person."
  [hooks {:keys [notice!] :as context}]
  (when (seq hooks) {:hooks hooks :context context :notice! notice! :told (atom {})}))

(defn for-agents
  "The same for the calls of helper agents."
  [run]
  (some-> run (assoc-in [:context :agent?] true)))

(defn- call-hook
  "Calls a hook with its event. Returns :value, or :error after the person was told.
  The same problem is told once, until the hook works again."
  [{:keys [context notice! told]} hook ms f event consequence]
  (let [{:keys [error] :as outcome} (run-limited ms #(f (merge context event)))
        text (when error (explain error))]
    (when (not= text (get (first (swap-vals! told assoc hook text)) hook))
      (when text (notice! (str "Hook " hook " failed: " text " " consequence))))
    outcome))

(def ^:dynamic *notes*
  "Collects what hooks add to the result of the cell that runs."
  nil)

(def ^:private note-limit 4000)

(defn- refusal
  "The text for the model if the hook does not let a call run, or nil."
  [{{:keys [before-call]} :hooks :as run} event]
  (when before-call
    (let [{:keys [value error]} (call-hook run "before-call" (:waiting limits) before-call event
                                           "It refuses every call until it works. Repair the hooks file, then use (reload).")]
      (cond error "Not run. The user's hook that checks calls failed, and nothing runs without it. Tell the user, who can repair it."
            (string? value) (str "Not run. " (str/trim value))
            value "Not run. A hook of the user refuses this call."))))

(defn- after! [{{:keys [after-call]} :hooks :as run} event]
  (when after-call
    (let [{:keys [value]} (call-hook run "after-call" (:waiting limits) after-call event "Results are unchanged.")]
      (when (and *notes* (string? value) (not (str/blank? value)))
        (swap! *notes* conj (subs value 0 (min note-limit (count value))))))))

(defn around
  "Operations whose calls go through the hooks while active? is true."
  [{{:keys [before-call after-call]} :hooks :as run} active? operations]
  (if-not (or before-call after-call)
    operations
    (into (empty operations)
          (for [[name {:keys [invoke] :as operation}] operations]
            [name (assoc operation :invoke
                         (fn [& args]
                           (if-not (active?)
                             (apply invoke args)
                             (let [event {:function name :args (walk/keywordize-keys (vec args))}]
                               (when-let [reason (refusal run event)] (throw (ex-info reason {:hook true})))
                               (let [result (try (apply invoke args)
                                                 (catch InterruptedException e (throw e))
                                                 (catch Exception e (after! run (assoc event :error (explain e))) (throw e)))]
                                 (after! run (assoc event :result result))
                                 result)))))]))))

(defn cell
  "Runs a cell of a model through the hooks. evaluate returns its text, or a map with
  its :content and whether it :failed. Returns that and the notes of the hooks for the
  model. A cell that may not run gives the reason as :content, and :refused."
  [run code evaluate]
  (if-not run
    [(evaluate) nil]
    (let [event {:function "repl" :args [code]}]
      (if-let [reason (refusal run event)]
        [{:content reason :refused true} nil]
        (binding [*notes* (atom [])]
          (let [{:keys [content failed] :as result} (evaluate)]
            (after! run (assoc event (if failed :error :result) (if (string? result) result content)))
            [result (not-empty (str/join "\n\n" @*notes*))]))))))

(defn on-requests
  "A connection whose requests go through the hook. It gets the :model and the :body
  as the protocol has it, without the credentials."
  [connection {{:keys [before-request]} :hooks :as run}]
  (when connection
    (if-not before-request
      (dissoc connection :before-request)
      (assoc connection :before-request
             (fn [model body]
               (let [change (fn [event]
                              (when-some [changed (before-request event)]
                                (when-not (map? changed) (throw (ex-info "It must return the body as a map, or nil." {})))
                                ;; Finds a value that cannot be sent, without writing the whole chat twice.
                                (and (json/write-str (into {} (remove (fn [[k v]] (identical? v (get body k)))) changed))
                                     changed)))]
                 (or (:value (call-hook run "before-request" (:waiting limits) change {:model model :body body} "Requests are unchanged."))
                     body)))))))

(defn functions
  "The person's own functions as operations."
  [hooks]
  (update-vals (:functions hooks) (fn [{:keys [invoke] :as function}]
                                    (assoc function :invoke (fn [& args] (apply invoke (walk/keywordize-keys (vec args))))))))

(defn start!
  "Starts the timers and, for a chat that has just opened, its first hook. Returns a
  function that ends them."
  [{{:keys [session-start timers]} :hooks :as run} opened?]
  (let [beside (fn [name f] (call-hook run name (:beside limits) f nil "The chat goes on."))
        threads (cond-> (mapv (fn [[name {:keys [every run]}]]
                                #(while true
                                   (Thread/sleep (long (* 1000 every)))
                                   ;; Never twice at the same time.
                                   (some-> ^Thread (:thread (beside (str "timer " name) run)) .join)))
                              timers)
                  (and session-start opened?) (conj #(beside "session-start" session-start)))
        threads (mapv (fn [work] (Thread/startVirtualThread #(try (work) (catch InterruptedException _)))) threads)]
    #(run! (fn [^Thread thread] (.interrupt thread)) threads)))
