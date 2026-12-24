(ns parensail.live
  "A session can replace presentation functions and add commands without
  loading its workspace into the host. Prepare a candidate in a new sandbox,
  test all its definitions from outside it, then swap one reference."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [parensail.live.store :as store]
            [parensail.repl.host :as repl]
            [parensail.views :as views])
  (:import [java.io Closeable IOException]
           [java.util.concurrent ExecutionException]))

;; These are the only application calls that accept results from the image.
;; The caller still owns escaping, control flow, consent and actual effects.
(def ^:private views
  {"parensail.views/turn-summary" #'views/turn-summary
   "parensail.views/changes-heading" #'views/changes-heading
   "parensail.views/change-list" #'views/change-list
   "parensail.views/token-summary" #'views/token-summary})

(defn- fail [text] (throw (ex-info text {})))

(defn- command [target]
  (when (string? target) (second (re-matches #"live(/[a-z][a-z0-9-]{0,47})" target))))

(defn- check-entry! [reserved {:keys [target source checks]}]
  (let [slash (command target)]
    (when-not (or (contains? views target) (and slash (not (contains? reserved slash))))
      (fail "Use an editable target from (self/status), or live/NAME for a new non-conflicting command."))
    (when-not (and (string? source) (<= 1 (count source) 24000))
      (fail "Supply a defn as text, up to 24000 characters."))
    (when-not (and (vector? checks) (<= 1 (count checks) 24)
                   (every? (fn [{:keys [args expect]}]
                             (and (vector? args) (string? expect) (<= (count expect) 16384)
                                  (if slash (and (= 1 (count args)) (string? (first args)))
                                      (= (count args) (count (first (:arglists (meta (views target)))))))))
                           checks))
      (fail "Provide 1–24 examples: [{:args [arg ...] :expect \"text\"}]. A new command accepts one string."))))

(defn- validate! [reserved entries]
  (when-not (and (vector? entries) (<= (count entries) 32) (every? map? entries)
                 (= (count entries) (count (set (map :target entries)))))
    (fail "A live profile can hold up to 32 distinct definitions."))
  (run! #(check-entry! reserved %) entries)
  entries)

(defn- close-worker! [worker]
  (when worker (.close ^Closeable worker)))

(defn- interrupted! []
  (when (Thread/interrupted) (throw (InterruptedException.))))

(defn- request! [worker request]
  (interrupted!)
  (try
    (let [value (repl/run! worker "live" request)]
      (when (or (> (count value) 16384) (re-find #"[\p{Cc}&&[^\r\n\t]]|[\u202a-\u202e\u2066-\u2069]" value))
        (fail "Live output contained terminal controls or exceeded 16384 characters."))
      value)
    (catch ExecutionException e (throw (ex-info "Live worker communication failed." {} e)))
    (catch IOException e (throw (ex-info "Live worker disconnected." {} e)))))

(defn- verify-cases! [worker entries]
  (doseq [{:keys [target checks]} entries
          [i {:keys [args expect]}] (map-indexed vector checks)]
    (let [actual (request! worker ["call" target args])]
      (when-not (= actual expect)
        (fail (str target " example " (inc i) " failed. Expected " (pr-str (subs expect 0 (min 200 (count expect))))
                   ", got " (pr-str (subs actual 0 (min 200 (count actual)))) ".")))))
  (reduce + (map (comp count :checks) entries)))

(defn- build! [{:keys [workspace reserved]} entries]
  (validate! reserved entries)
  (when (seq entries)
    ;; No application credentials, grants, prelude, broker, writable paths,
    ;; additional tools, or network. A failed candidate cannot mutate the old VM.
    (let [worker (repl/start workspace {:read-only? true})]
      (try
        (doseq [{:keys [target source]} entries] (request! worker ["define" target source]))
        (verify-cases! worker entries)
        worker
        (catch Throwable e (close-worker! worker) (throw e))))))

(defn open [settings reserved]
  (let [storage (select-keys settings [:workspace :state-dir :no-history])
        initial (try
                  (let [{:keys [entries previous revision]} (store/load-profile storage)]
                    (when previous (validate! reserved previous))
                    {:entries (validate! reserved (or entries [])) :previous previous :revision revision
                     :saved (or entries [])})
                  (catch clojure.lang.ExceptionInfo e
                    {:entries [] :saved [] :blocked (ex-message e)}))]
    {:state (atom initial) :storage storage :workspace (:workspace settings) :reserved reserved
     :notify! (fn [text] (when-let [emit (:event! settings)] (emit {:type :notice :text text})))}))

(defn close! [{:keys [state]}]
  (when state
    (locking state
      (let [[old] (reset-vals! state {:closed? true :entries []})]
        (close-worker! (:worker old))))))

(defn- entry [entries target]
  (some #(when (= target (:target %)) %) entries))

(defn definition [image target]
  (when image (entry (:entries @(:state image)) target)))

(defn status [{:keys [state]}]
  (if-not state
    {:enabled false :enable "Start with --dev to use live definitions."}
    (let [{:keys [entries saved previous blocked]} @state]
      (cond-> {:enabled true :editable (vec (keys views)) :active (mapv :target entries)
               :commands (vec (keep (comp command :target) entries)) :unsaved (not= entries saved)
               :undo (boolean previous)
               :scope "Only this session until saved. New live/NAME commands take a string and return text. Read-only, offline sandbox; no host operations."}
        blocked (assoc :error blocked)))))

(defn- require-open! [state]
  (when (:closed? @state) (fail "Live session closed.")))

(defn- activate! [state entries worker]
  (let [[old] (swap-vals! state #(assoc % :worker worker :entries entries :previous (:entries %)))]
    (close-worker! (:worker old))))

(defn call! [{:keys [state] :as image} target args]
  (locking state
    (require-open! state)
    (if-not (definition image target)
      (if-let [f (views target)]
        (try (apply f (walk/keywordize-keys args))
             (catch RuntimeException e (throw (ex-info (str "Invalid arguments for " target ": " (ex-message e)) {} e))))
        (fail "No such live function. See (self/status)."))
      (try
        (let [worker (or (:worker @state) (let [w (build! image (:entries @state))]
                                            (swap! state assoc :worker w) w))]
          (request! worker ["call" target args]))
        (catch InterruptedException e
          ;; Esc or a newer view, not a defect. The abandoned worker may still
          ;; answer, so replace it, but keep every definition.
          (let [[old] (swap-vals! state dissoc :worker)] (close-worker! (:worker old)))
          (throw e))
        (catch Exception e
          ;; Never run a failing saved definition at every keystroke.
          (activate! state [] nil)
          (throw (ex-info (str "Returned to built-ins. " (ex-message e)) {} e)))))))

(defn render [image f & args]
  (let [target (when image (str (symbol f)))]
    (if (and image (definition image target))
      (try (call! image target args)
           (catch clojure.lang.ExceptionInfo e
             ((:notify! image) (ex-message e))
             (apply f args)))
      (apply f args))))

(defn check-candidate! [image proposal]
  (close-worker! (build! image (:entries proposal)))
  {:verified (get-in proposal [:change :target]) :examples (count (get-in proposal [:change :checks]))})

(defn- examples [cases]
  (when (vector? cases)
    (mapv (fn [check]
            (when-not (map? check) (fail "Each example needs :args and :expect."))
            {:args (walk/keywordize-keys (get check "args" (:args check)))
             :expect (get check "expect" (:expect check))}) cases)))

(defn propose [image target source cases]
  (let [entries (:entries @(:state image))
        proposal {:target target :source source :checks (examples cases)}
        prior (entry entries target)]
    (check-entry! (:reserved image) proposal)
    (when (= source (:source prior)) (fail "The definition did not change."))
    (let [provided (set (map :args (:checks proposal)))
          keep-old (remove #(contains? provided (:args %)) (:checks prior))
          proposal (update proposal :checks into keep-old)
          updated (if prior (mapv #(if (= target (:target %)) proposal %) entries) (conj entries proposal))]
      {:before entries :entries (validate! (:reserved image) updated) :change proposal})))

(defn challenge [{:keys [reserved]} {:keys [change entries] :as proposal} cases]
  (let [checks (examples cases)
        tried (set (map :args (:checks change)))]
    (when-not (some #(not (contains? tried (:args %))) checks)
      (fail "The reviewer must supply at least one new input and its exact expected output."))
    (let [changed (update change :checks into checks)]
      (assoc proposal :change changed
             :entries (validate! reserved (mapv #(if (= % change) changed %) entries))))))

(defn- receipt [entries]
  {:definitions (count entries) :passed (reduce + (map (comp count :checks) entries))})

(defn apply-proposal! [{:keys [state] :as image} {:keys [before entries change]}]
  (locking state
    (require-open! state)
    (when-not (= before (:entries @state)) (fail "The active definitions changed. Inspect before applying."))
    (let [worker (build! image entries)]
      (activate! state entries worker)
      (assoc (receipt entries) :applied (:target change)))))

(defn verify! [{:keys [state] :as image}]
  (locking state
    (require-open! state)
    (let [entries (:entries @state)]
      (close-worker! (build! image entries))
      (receipt entries))))

(defn restore! [{:keys [state] :as image} builtin?]
  (locking state
    (require-open! state)
    (let [entries (if builtin? [] (:previous @state))]
      (when-not entries (fail "No earlier live image."))
      (activate! state entries (build! image entries))
      (status image))))

(defn persist! [{:keys [storage state] :as image} approve]
  (let [{:keys [entries revision blocked saved]} @state]
    (require-open! state)
    (when blocked (fail blocked))
    (when (= entries saved) (fail "No unsaved definitions."))
    ;; The person can run a definition before answering, so don't hold the image.
    (when approve
      (approve {:save-definitions (if (seq entries) (str/join "\n\n" (map :source entries)) "Restore built-ins")
                :cwd (:workspace storage)}))
    (locking state
      (when-not (= [entries revision] ((juxt :entries :revision) @state))
        (fail "The definitions changed before the save. Review them and save again."))
      (verify! image)
      (let [record (store/save! storage revision entries saved)]
        (swap! state assoc :revision (:revision record) :saved entries)
        (assoc (receipt entries) :saved true)))))

(defn commands [{:keys [state] :as image}]
  (when state
    (into {} (for [{:keys [target]} (:entries @state) :let [name (command target)] :when name]
               [name {:name name :section "Live" :args "[TEXT]" :lane :inspect
                      :help (str "Run " target " in the read-only live image")
                      :run (fn [{:keys [say]} arg] (say (call! image target [(or arg "")])))}]))))
