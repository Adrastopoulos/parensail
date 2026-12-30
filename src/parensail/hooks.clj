(ns parensail.hooks
  "Functions of the person that take part in the work of a chat. They come from
  one trusted Clojure file, which only config.edn can name, and run in the core.
  A check that fails refuses the call. An error in any other hook changes nothing
  except that the person hears of it."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.security.policy :as policy]
            [parensail.session.attachment :as attachment])
  (:import [java.io File]
           [java.util.concurrent Callable CancellationException CompletableFuture ExecutionException Executors ExecutorService
            FutureTask LinkedBlockingQueue RejectedExecutionException ThreadFactory ThreadPoolExecutor TimeUnit]))

(def limit-ms "How long a call waits for its check." 10000)

(def ^:private taken
  "Namespaces of the REPL that are not free for the person's functions."
  #{"agent" "app" "clojure" "code" "file" "git" "goal" "host" "io" "job" "json" "mcp" "memory" "model" "peer" "policy" "project" "repl" "rule"
    "runtime" "self" "session" "sh" "skill" "str" "user" "web"})

(defn- check! [ok? & text]
  (when-not ok? (throw (ex-info (str "The hooks file is not valid. " (str/join text)) {}))))

(def ^:private store-keys #{:find :list :save :correct :forget})

(defn- check-stores! [stores]
  (check! (or (nil? stores) (map? stores)) ":memory must be a map.")
  (doseq [[scope store] stores]
    (check! (and (string? scope) (re-matches #"[a-z][a-z0-9-]*" scope) (not (#{"project" "global"} scope)))
            "Name a store in :memory with a word such as \"shared\", but not \"project\" or \"global\". See " (pr-str scope) ".")
    (check! (and (map? store) (:find store)) "The store " (pr-str scope) " needs the function :find.")
    (doseq [[k v] store]
      (check! (or (store-keys k) (= :with-prompts k)) "Unknown key in the store " (pr-str scope) ": " (pr-str k) ".")
      (check! (if (store-keys k) (fn? v) (boolean? v)) (pr-str k) " of the store " (pr-str scope) " must be "
              (if (store-keys k) "a function." "true or false.")))))

(defn- checked [{:keys [functions memory] :as hooks}]
  (check! (map? hooks) "Its last value must be a map.")
  (doseq [[k v] (dissoc hooks :functions :memory)]
    (check! (#{:activity :beside :before-call :on-cell :on-message :on-waiting} k) "Unknown key: " (pr-str k) ".")
    ;; compose keeps the observers of cells apart, so that one that hangs holds up only itself.
    (check! (or (fn? v) (and (= :on-cell k) (vector? v) (seq v) (every? fn? v))) (pr-str k) " must be a function."))
  (check-stores! memory)
  (check! (or (nil? functions) (map? functions)) ":functions must be a map.")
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
  [{:keys [functions memory] :as hooks}]
  (vec (concat (sort (map name (keys (dissoc hooks :functions :memory)))) (map #(str "memory " %) (sort (keys memory))) (sort (keys functions)))))

;; Running

(defn- late [ms]
  (ex-info (str "It did not end in " (/ ms 1000.0) " s.") {:late true}))

(defn run-limited
  "Calls f on a thread of its own for at most ms. Returns its :value or the :error,
  which has :late in its data if the time was over. A function that goes on after its interrupt is left behind. A platform
  thread, because a loop without a pause would take a carrier of all virtual ones."
  [ms f]
  (let [outcome (promise)
        thread (doto (Thread. ^Runnable #(deliver outcome (try {:value (f)} (catch Throwable e {:error e}))) "hook") (.setDaemon true) .start)]
    (try
      (or (deref outcome ms nil)
          (do (.interrupt thread)
              {:error (late ms)}))
      (catch InterruptedException e (.interrupt thread) (throw e)))))

(defn- explain [^Throwable e] (or (ex-message e) (.getSimpleName (class e))))

(defn- observers
  "Each observer of cells with a thread of its own, which ends when it is idle. It
  makes the calls of its observer one after the other, so also one that hangs has no
  second thread."
  [on-cell]
  (mapv (fn [observe]
          (let [^ThreadFactory threads (.factory (.daemon (.name (Thread/ofPlatform) "hook")))]
            {:observe observe
             :calls (doto (ThreadPoolExecutor. 1 1 1 TimeUnit/SECONDS (LinkedBlockingQueue.) threads) (.allowCoreThreadTimeOut true))}))
        (if (fn? on-cell) [on-cell] on-cell)))

(defn open
  "What the hooks of one session need: the :hooks, the :context that each gets, and
  notice!, which shows a line to the person."
  [hooks {:keys [notice!] :as context}]
  (when (seq hooks)
    {:hooks hooks :context context :notice! notice! :told (atom #{})
     :cells (some-> (:on-cell hooks) observers)
     :messages (Executors/newSingleThreadExecutor (.factory (.daemon (Thread/ofPlatform))))}))

(defn for-agents
  "The same for the calls of helper agents."
  [run]
  (some-> run (assoc-in [:context :agent?] true)))

(defn- report!
  "Tells the person about each problem of a hook once."
  [{:keys [notice! told]} hook error consequence]
  (when error
    (let [text (str "Hook " hook " failed: " (explain error) " " consequence)]
      (when-not (contains? (first (swap-vals! told conj text)) text) (notice! text)))))

(defn refusal
  "The text for the model if the person's check does not let a call run, or nil."
  [{{:keys [before-call]} :hooks :keys [context] :as run} function args]
  (when before-call
    (let [{:keys [value error]} (run-limited limit-ms #(before-call (assoc context :function function :args args)))]
      (report! run "before-call" error "It refuses every call until it works. Repair the hooks file, then use (reload).")
      (cond error "Not run. The user's hook that checks calls failed, and nothing runs without it. Tell the user, who can repair it."
            (string? value) (str "Not run. " (str/trim value))
            value "Not run. A hook of the user refuses this call."))))

(defn around
  "Operations whose calls are checked while active? is true."
  [{{:keys [before-call]} :hooks :as run} active? operations]
  (if-not before-call
    operations
    (into (empty operations)
          (for [[name {:keys [invoke] :as operation}] operations]
            [name (assoc operation :invoke
                         (fn [& args]
                           (when-let [reason (when (active?) (refusal run name (walk/keywordize-keys (vec args))))]
                             (throw (ex-info reason {:hook true})))
                           (apply invoke args)))]))))

(defn- start-each!
  "Starts the observers in order. Returns nothing, but begun gets each one that can have
  a function for the end, the last one first, also if this is interrupted."
  [{:keys [cells hooks context] :as run} details begun]
  ;; A helper that began before (reload) can have the lock of an older release here.
  (doseq [{:keys [observe ^ThreadPoolExecutor calls]} (if (vector? cells) cells (observers (:on-cell hooks)))]
    (let [end (atom nil)
          start (FutureTask. ^Callable #(reset! end (observe (merge context details))))]
      (.execute calls start)
      (try
        (when (= ::late (deref start limit-ms ::late))
          (report! run "on-cell" (late limit-ms) "The chat goes on."))
        (catch ExecutionException e (report! run "on-cell" (ex-cause e) "The chat goes on."))
        (finally
          ;; One that still runs can return its function later. One that waits
          ;; behind a call that hangs must neither run later nor pile up.
          (when (if (.cancel start true) (not (.remove calls start)) (fn? @end))
            (vswap! begun conj {:calls calls :end end})))))))

(defn- end!
  "Calls the function for the end, if there is one. Its time begins now, and not when it
  began to wait for an earlier call."
  [run end outcome]
  (when (fn? @end)
    (let [call (FutureTask. ^Callable #(@end outcome))]
      (.execute (CompletableFuture/delayedExecutor (long limit-ms) TimeUnit/MILLISECONDS)
                #(when (.cancel call true) (report! run "on-cell" (late limit-ms) "The chat goes on.")))
      (.run call)
      (Thread/interrupted)
      (try @call
           (catch CancellationException _)
           (catch ExecutionException e (report! run "on-cell" (ex-cause e) "The chat goes on."))))))

(defn- end-each!
  "Ends the observers in the order of begun. Each waits for the one before, but not
  longer than the limit. No thread waits. Returns a future for the last one."
  ^CompletableFuture [run begun outcome]
  (reduce (fn [^CompletableFuture before {:keys [^ThreadPoolExecutor calls end]}]
            (.thenCompose before
                          (fn [_]
                            (let [done (CompletableFuture.)]
                              ;; Behind the start on the same thread, so a late start has returned.
                              (.execute calls #(try (end! run end outcome) (finally (.complete done nil))))
                              (.completeOnTimeout done nil (long limit-ms) TimeUnit/MILLISECONDS)))))
          (CompletableFuture/completedFuture nil) begun))

(defn in-cell!
  "Runs an approved cell between the two calls of its observers. The calls of one
  observer run one at a time. The cell itself may work beside others."
  [run details failed? work]
  (let [begun (volatile! ()) outcome (volatile! :failed)]
    (try
      (start-each! run details begun)
      (let [result (work)]
        (when-not (failed? result) (vreset! outcome :succeeded))
        result)
      (catch InterruptedException e (vreset! outcome :stopped) (throw e))
      (finally
        (when (seq @begun)
          (let [ended (end-each! run @begun @outcome)]
            ;; Esc stops waiting for the cell. Do not wait for its hook either.
            (when-not (= :stopped @outcome) (deref ended limit-ms nil))))))))

(defn heard!
  "Gives a message of the conversation to the person's hook. Nobody waits for it, and
  it gets them one after the other."
  [{{:keys [on-message]} :hooks :keys [context ^ExecutorService messages] :as run} {:keys [role content skipped?]}]
  (when (and on-message (#{"user" "assistant"} role) (not skipped?) (not (str/blank? content)))
    (.execute messages #(report! run "on-message"
                                 (try (on-message (assoc context :role role :content (attachment/without-embedded content))) nil
                                      (catch Throwable e e))
                                 "The chat goes on."))))

(def ^:private patience-ms "How long a chat waits before it calls for the person." 60000)

(defn waits!
  "The chat waits for the person from now on. If still? is true after a minute, the
  hook gets the :reason and the :text, once. Nobody waits for it."
  [{{:keys [on-waiting]} :hooks :keys [context ^ExecutorService messages] :as run} waiting still?]
  (when on-waiting
    (.execute (CompletableFuture/delayedExecutor (long patience-ms) TimeUnit/MILLISECONDS)
              #(when (still?)
                 ;; The chat can close at this moment.
                 (try (.execute messages (fn [] (report! run "on-waiting"
                                                         (try (on-waiting (merge context waiting)) nil (catch Throwable e e))
                                                         "The chat goes on.")))
                      (catch RejectedExecutionException _))))
    nil))

(defn functions
  "The person's own functions as operations. Each gets the context before its arguments."
  [{:keys [hooks context]}]
  (update-vals (:functions hooks) (fn [{:keys [invoke] :as function}]
                                    (assoc function :invoke (fn [& args] (apply invoke context (walk/keywordize-keys (vec args))))))))

(def ^:private farewell-ms "How long hooks can finish their work when the chat ends." 2000)

(defn start!
  "Starts the hook that runs beside the chat. Returns a function that ends the hooks."
  [{{:keys [beside]} :hooks :keys [context ^ExecutorService messages] :as run}]
  (let [work #(try (beside context)
                   (catch InterruptedException _)
                   (catch Throwable e (report! run "beside" e "It has ended. The chat goes on.")))
        thread (when beside (doto (Thread. ^Runnable work "hook-beside") (.setDaemon true) .start))]
    (fn []
      (when messages
        (.shutdown messages)
        (.awaitTermination messages farewell-ms TimeUnit/MILLISECONDS)
        (.shutdownNow messages))
      (when thread
        (.interrupt thread)
        (.join thread (long farewell-ms))))))

;; Composing

(defn- fail!
  "Throws the errors, if there are any, as one."
  [errors]
  (when-let [[error & more] (seq errors)]
    (throw (if more (ex-info (str/join "; " (distinct (map explain errors))) {} error) error))))

(defn- first-refusal [checks]
  (fn [call] (some #(% call) checks)))

(defn- tell-each [listeners]
  (fn [news]
    (fail! (reduce (fn [errors listener]
                     (try (listener news) errors
                          (catch InterruptedException e (throw e))
                          (catch Throwable e (conj errors e))))
                   [] listeners))))

(defn- beside-each [workers]
  (fn [{:keys [notice!] :as context}]
    (let [run {:notice! notice! :told (atom #{})}
          threads (mapv (fn [work]
                          (doto (Thread. ^Runnable #(try (work context)
                                                         (catch InterruptedException _)
                                                         (catch Throwable e (report! run "beside" e "It has ended. The chat goes on.")))
                                         "hook-beside")
                            (.setDaemon true) .start))
                        workers)]
      (try
        (run! #(.join ^Thread %) threads)
        (finally
          (run! #(.interrupt ^Thread %) threads)
          (run! #(.join ^Thread % (long farewell-ms)) threads))))))

(def ^:private combine
  {:before-call first-refusal :on-cell #(into [] (mapcat (fn [f] (if (fn? f) [f] f))) %) :on-message tell-each :on-waiting tell-each :beside beside-each
   :activity (fn [readers] (fn [context] (into [] (mapcat #(% context)) readers)))})

(defn- union [k parts]
  (let [entries (keep k parts)
        twice (for [[name n] (frequencies (mapcat keys entries)) :when (< 1 n)] name)]
    (check! (empty? twice) "More than one of the composed maps has " (str/join ", " (map pr-str (sort twice))) " in " (pr-str k)
            ". Rename or remove all but one.")
    (into {} entries)))

(defn compose
  "One map of hooks from several independent ones, for the last value of the hooks file.
  Every function for the same event stays active, in the order of the maps:

  :activity                Each reader adds rows to the operator's view.
  :before-call             The first refusal counts. A check that fails refuses the call.
  :on-cell                 Starts in order and ends in reverse order. One that fails or
                           hangs does not keep the others from their start or their
                           end. Each has the time limit for itself.
  :on-message :on-waiting  Each gets the news, also after another fails.
  :beside                  All run at the same time, and all end with the chat.

  Together the functions for another event have its time limit. Throws if a map is not
  valid, or if two maps have the same name in :functions or :memory."
  [& parts]
  (run! checked parts)
  (checked (into {} (concat (for [k [:functions :memory] :let [entries (union k parts)] :when (seq entries)]
                              [k entries])
                            (for [[k together] combine :let [fs (keep k parts)] :when (seq fs)]
                              [k (if (next fs) (together (vec fs)) (first fs))])))))
