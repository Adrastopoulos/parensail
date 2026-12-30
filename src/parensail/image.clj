(ns parensail.image
  "The core's side of the live image: its process, its definitions and its
  recovery. Every definition arrives through this namespace, so the core knows
  exactly how the running image differs from the release."
  (:refer-clojure :exclude [reset!])
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.image.store :as store]
            [parensail.agent.introspection :as introspection]
            [parensail.protocol.link :as link]
            [parensail.workspace.process :as process]
            [parensail.security.sandbox :as sandbox]
            [parensail.protocol.transfer :as transfer])
  (:import [java.io InputStream]))

(def ^:private start-ms "For the interface, in a process that runs." 20000)
(def ^:private trial-ms 15000)
(def ^:private hang-ms 10000)
;; A computer that is too busy can delay every answer of a sound process this long.
(def ^:private starved-ms 60000)
(def ^:private boot-ms "For the process and its definitions." starved-ms)
(def ^:private crash-limit 3)
;; Requests that changed code can send without a sign of the person.
(def ^:private attended-requests 200)
(def ^:private unattended-requests 1000)
(def ^:private source-limit 48000)
(def ^:private entry-limit 200)

(defn- fail [text] (throw (ex-info text {})))

(defn- within
  "Runs f on another thread. Throws an error with text if it takes longer than ms."
  [ms text f]
  (let [job (future (f))]
    (try
      (let [value (deref job ms ::late)]
        (when (= ::late value) (fail text))
        value)
      (catch java.util.concurrent.ExecutionException e (throw (ex-cause e)))
      (finally (future-cancel job)))))

(defn- last-output
  "Keeps the end of what a process writes to its error stream."
  [^InputStream stream]
  (let [tail (atom "")]
    (Thread/startVirtualThread
     #(try (let [buffer (byte-array 2048)]
             (loop []
               (let [n (.read stream buffer)]
                 (when (pos? n)
                   (swap! tail (fn [s] (let [s (str s (String. buffer 0 n))] (subs s (max 0 (- (count s) 2000))))))
                   (recur)))))
           (catch java.io.IOException _)))
    tail))

(defonce ^:private prepared (atom nil))

(defn prepare!
  "Starts a process for the first image that this application opens. Every image
  starts in the same way, so this can come before the settings are known."
  []
  (clojure.core/reset! prepared (future (process/launch! sandbox/launch-image))))

(defn- launch! ^Process []
  (let [early (first (reset-vals! prepared nil))
        proc (when early (try @early (catch java.util.concurrent.ExecutionException _)))]
    (if (some-> ^Process proc .isAlive) proc (process/launch! sandbox/launch-image))))

(defn- spawn!
  "Starts one image process with definitions loaded. Returns it with its :link.
  Calls on-end with the process if it ends without :stop!."
  [definitions options on-end]
  (let [proc (launch!)
        errors (last-output (.getErrorStream proc))
        stopping? (volatile! false)
        started (promise)
        peer (link/open (.getInputStream proc) (.getOutputStream proc)
                        (assoc options :on-close
                               (fn [reason]
                                 (when-not @stopping?
                                   (Thread/startVirtualThread
                                    #(when-let [running (deref started boot-ms nil)] (on-end running reason)))))))
        peer (assoc peer ::conversation (transfer/outlet peer :messages []))
        stop! (fn [] (vreset! stopping? true) (link/close! peer) (process/terminate! proc))
        running {:link peer :process proc :errors errors :stop! stop!}]
    (try
      (within boot-ms "The live image did not start." #(link/call! peer :boot definitions))
      (deliver started running)
      running
      (catch Throwable e
        (stop!)
        (throw (if (:closed (ex-data e))
                 (ex-info (str "The live image stopped while starting. " (str/trim @errors)) {})
                 e))))))

(defn send-messages!
  "Makes the image at this link have the messages of the conversation. Returns
  whether that needed a change."
  [link messages]
  ;; During an update, an image of the release before can still run.
  (when-let [conversation (::conversation link)]
    (transfer/send! conversation (vec messages))))

;; Trial. A spare image runs one scripted turn before a change goes live.

(def ^:private trial-prompt "Live image trial prompt")
(def ^:private trial-answer "Live image trial answer")

(defn- trial-turn! [peer script]
  (within trial-ms "The changed agent loop did not finish a test turn."
          #(link/call! peer :turn {:workspace "/trial" :model "trial" :operations {}} trial-prompt))
  (let [{:keys [requests evaluated] messages :transcript} @script
        contents (fn [request] (keep :content request))]
    (cond
      (not= ["(+ 20 22)"] evaluated)
      (fail "The changed agent loop did not run the model's tool call exactly once.")
      (not (some #(str/includes? (str %) trial-prompt) (contents (first requests))))
      (fail "The changed agent loop did not send the user's prompt to the model.")
      (not (some #(and (= "tool" (:role %)) (= "trial_1" (:tool_call_id %)) (str/includes? (str (:content %)) "42"))
                 (last requests)))
      (fail "The changed agent loop did not send the tool result back to the model.")
      (not= trial-answer (:content (peek messages)))
      (fail "The changed agent loop did not return the model's answer."))))

(defn- trial-options [script]
  {:updates (into {} (for [op [:request :transcript]]
                       [op (fn [change] (swap! script update op #(transfer/apply-change (or % [nil]) change)))]))
   :calls {:complete (fn [_]
                       (let [n (count (:requests (swap! script #(update % :requests (fnil conj []) (:request %)))))]
                         [(case n
                            1 {:role "assistant" :content ""
                               :tool_calls [{:id "trial_1" :type "function"
                                             :function {:name "repl" :arguments "{\"title\":\"Add\",\"code\":\"(+ 20 22)\"}"}}]}
                            2 {:role "assistant" :content trial-answer}
                            (fail "The changed agent loop kept calling the model after it answered."))]))
           :cell (fn [code & _] (swap! script update :evaluated (fnil conj []) code) "42")
           :on-request (constantly nil)
           :compact (constantly nil)
           :checkpoint (constantly nil)}})

(def ^:private trial-view
  {:id "00000000-0000-4000-8000-000000000000" :saved? false :state {:model "trial" :messages []}
   :policy {:mode :workspace :grants #{} :commands #{} :search :ask} :paths [] :settings {:workspace "/trial"}
   :meter {} :skills {} :sources [] :web-results [] :functions {} :jobs {} :windows {} :build {:mode :installed}
   :live {:definitions [] :saved? true :undo 0}})

(defn- trial-interface! [peer script]
  (let [plain (fn [{:keys [rows]}] (str/replace (str/join "\n" rows) #"\u001b\[[0-9;:]*m" ""))
        shows? (fn [text] #(some-> (:frame @script) plain (str/includes? text)))
        await! (fn [ready? problem]
                 (loop [n 500]
                   (cond (:defect @script) (fail (str "The changed terminal failed: " (:defect @script)))
                         (link/closed? peer) (fail "The changed terminal crashed.")
                         (ready?) true
                         (zero? n) (fail problem)
                         :else (do (Thread/sleep 10) (recur (dec n))))))
        draft "draft 7312"]
    (link/tell! peer :session trial-view)
    (within trial-ms "The changed terminal did not start." #(link/call! peer :start {}))
    (link/tell! peer :size {:cols 80 :rows 24})
    (await! #(:frame @script) "The changed terminal did not draw.")
    (link/tell! peer :input draft)
    (await! (shows? draft) "The changed terminal does not show typed text.")
    (link/tell! peer :size {:cols 50 :rows 12})
    (await! #(and ((shows? draft)) (<= (count (get-in @script [:frame :rows])) 12))
            "The changed terminal does not fit a smaller window.")
    (link/tell! peer :input "\r")
    (await! #(= [draft] (:prompts @script)) "The changed terminal does not submit typed text with Enter.")
    (await! (shows? trial-answer) "The changed terminal does not show the answer.")
    (link/tell! peer :input "(exit)\r")
    (await! #(= :exit (:finished @script)) "The changed terminal cannot run (exit).")))

(defn- interface-options [script peer]
  {:calls {:prompt (fn [text _]
                     (swap! script update :prompts (fnil conj []) text)
                     (link/tell! @peer :event {:type :status :text "Thinking"})
                     (link/tell! @peer :event {:type :delta :text trial-answer})
                     nil)
           :finish (fn [outcome] (swap! script assoc :finished outcome) nil)
           :chats (constantly []) :candidates (constantly []) :directories (constantly []) :catalog (constantly [])
           :git-status (constantly nil) :jobs (constantly []) :cancel-work (constantly nil)}
   :tells {:frame (fn [frame] (swap! script assoc :frame frame))
           :defect (fn [text] (swap! script assoc :defect text))}})

(defn- try-out! [definitions]
  (let [script (atom {})
        peer (promise)
        {:keys [link stop!]} (spawn! definitions
                                     (merge-with into (trial-options script) (interface-options script peer))
                                     (fn [& _]))]
    (deliver peer link)
    (try (trial-turn! link script)
         (trial-interface! link script)
         (finally (stop!)))))

;; Conversation messages. The core restores a provider's private reasoning only
;; onto the exact message that produced it.

(defn- keep-native! [{:keys [natives]} message]
  (if (seq (dissoc (meta message) ::transfer/ref))
    (let [ref (or (transfer/reference message) (str (random-uuid)))
          message (transfer/refer-to message ref)]
      (swap! natives assoc ref message)
      message)
    message))

(defn- message? [{:keys [role content tool_calls tool_call_id] :as message}]
  (and (map? message) (#{"system" "user" "assistant" "tool"} role) (string? content)
       (attachment/valid? message)
       (or (not= role "tool") (string? tool_call_id))
       (or (nil? tool_calls)
           (and (= role "assistant")
                (every? #(and (string? (:id %)) (string? (get-in % [:function :name]))
                              (string? (get-in % [:function :arguments])))
                        tool_calls)))))

(defn- transcript?
  "Whether the journal accepts these messages and a provider can continue them:
  one system message at the start, and one result for each tool call."
  [messages]
  (and (= "system" (:role (first messages)))
       (loop [open #{} [{:keys [role tool_calls tool_call_id]} & more :as left] (rest messages)]
         (cond
           (empty? left) (empty? open)
           (= role "tool") (and (contains? open tool_call_id) (recur (disj open tool_call_id) more))
           (or (seq open) (= role "system")) false
           (seq tool_calls) (let [ids (map :id tool_calls)]
                              (and (apply distinct? ids) (recur (set ids) more)))
           :else (recur open more)))))

(defn- check-transcript! [messages strict?]
  (when (and strict? (not (transcript? messages)))
    (throw (ex-info "The agent loop returned messages that cannot be saved or continued." {:defect true})))
  messages)

(defn- restore
  "The core's own copy of messages from the image. known-image? tells which
  images this conversation has, so live code cannot name another one."
  [{:keys [natives]} known-image? messages]
  (when-not (every? message? messages) (fail "The live image sent an invalid message."))
  (when-not (every? (or known-image? (constantly false)) (mapcat :images messages))
    (fail "The live image sent a reference to an image that is not part of this conversation."))
  (mapv (fn [message]
          (let [original (get @natives (transfer/reference message))]
            (if (= original message) original (with-meta message nil))))
        messages))

;; Definitions

(defn- base
  "Identifies the released text that a definition replaces, or nil for a new name."
  [name]
  (when-let [source (try (:source (introspection/source name)) (catch clojure.lang.ExceptionInfo _ nil))]
    (hash source)))

(defn- check-definition! [name source]
  (when-not (and (string? name) (re-matches #"parensail\.[A-Za-z0-9.*+!_?<>=-]+/[A-Za-z0-9*+!_?<>=-]+" name))
    (fail "Use a full name such as \"parensail.agent.loop/step\". A new command is \"parensail.commands.live.NAME/command\"."))
  (when-not (and (string? source) (not (str/blank? source)) (<= (count source) source-limit))
    (fail (str "Supply the source as text, up to " source-limit " characters."))))

(defn- put [entries entry]
  (if (some #(= (:name entry) (:name %)) entries)
    (mapv #(if (= (:name entry) (:name %)) entry %) entries)
    (conj entries entry)))

(defn definition [{:keys [state]} name]
  (some #(when (= name (:name %)) %) (:entries @state)))

(defn modified? [{:keys [state]}]
  (let [{:keys [entries evaluated?]} @state]
    (boolean (or evaluated? (seq entries)))))

(defn status [{:keys [state]}]
  (let [{:keys [entries saved versions evaluated? stale problem note]} @state]
    (cond-> {:definitions (mapv :name entries) :saved? (= entries saved) :undo (count versions)
             :evaluated? (boolean evaluated?)}
      (seq stale) (assoc :skipped (mapv :name stale))
      note (assoc :note note)
      problem (assoc :problem problem))))

(defn- changed! [{:keys [on-change] :as image}]
  (when on-change (on-change (status image))))

(defn- stop-image! [{:keys [state]}]
  (when-let [stop! (:stop! (:running (first (swap-vals! state dissoc :running))))] (stop!)))

(declare fallen!)

(defn- completely
  "Runs f to its end, also if the caller is interrupted. Half of a change could
  leave the person without an interface."
  [f]
  (let [done (promise)]
    (Thread/startVirtualThread #(deliver done (try [(f)] (catch Throwable e [nil e]))))
    (loop []
      (let [[value error :as outcome] (try @done (catch InterruptedException _ nil))]
        (cond (nil? outcome) (recur)
              error (throw error)
              :else value)))))

(defn- hung?
  "Whether the terminal of an image is stuck. An image that answers a call which
  needs nothing has time to run, so then a late terminal is stuck. Without that
  answer the computer can be busy, which takes longer to tell."
  [link]
  (let [answer (fn [op ms]
                 (try (within ms "late" #(link/call! link op))
                      (catch clojure.lang.ExceptionInfo e (when (= "late" (ex-message e)) ::late))))
        end (+ (System/nanoTime) (* 1000000 starved-ms))]
    (loop []
      (let [alive? (answer :ping hang-ms)]
        (cond
          (not= ::late alive?) (false? alive?)
          (not= ::late (answer :pulse 1000)) true
          (> (System/nanoTime) end) true
          :else (recur))))))

(defn- watch-health!
  "A terminal that hangs cannot ask for help. Its image must answer regularly."
  [image {:keys [link] :as running}]
  (Thread/startVirtualThread
   (fn []
     (loop []
       (Thread/sleep 3000)
       (when-not (link/closed? link)
         (if (hung? link)
           (fallen! image running "it stopped responding")
           (recur)))))))

(defn- running! [{:keys [state options start!] :as image}]
  (locking state
    (when (:closed? @state) (fail "The session is closed."))
    (let [{:keys [running entries]} @state]
      (if (and running (not (link/closed? (:link running))))
        running
        (let [_ (stop-image! image)
              started (spawn! entries options (fn [running reason] (fallen! image running reason)))]
          (swap! state assoc :running started :evaluated? false)
          (when start!
            (try (within start-ms "The live interface did not start." #(start! (:link started)))
                 (catch Throwable e (stop-image! image) (throw e)))
            (watch-health! image started))
          started)))))

(defn- run-or-release!
  "Starts the image. The person must get an interface, so live changes that
  cannot start are set aside."
  [{:keys [state start! on-note] :as image}]
  (locking state
    (try (running! image)
         (catch clojure.lang.ExceptionInfo e
           (let [{:keys [entries closed?]} @state]
             (when (or closed? (not start!) (empty? entries)) (throw e))
             (swap! state #(-> % (assoc :entries [] :proven []) (update :versions conj entries)))
             (when on-note
               (on-note (str "Running the release, because the live changes did not start: " (ex-message e)
                             "\n(live :undo) brings them back.")))
             (changed! image)
             (running! image))))))

(defn start! [image]
  (run-or-release! image)
  nil)

(defn- drop-unproven!
  "Returns to the definitions of the last complete turn. Returns a note, or nil
  if the running image had no newer change."
  [{:keys [state on-note] :as image} reason]
  (let [{:keys [entries proven evaluated?]} @state]
    (when (or evaluated? (not= entries proven))
      (let [lost (remove (set proven) entries)
            note (str "Live change rolled back" (when (seq lost) (str " (" (str/join ", " (map :name lost)) ")")) ": " reason)]
        ;; Until a new process runs, code of the old one can still act.
        (swap! state #(-> % (assoc :entries proven :evaluated? true :note note)
                          (update :versions (fn [versions] (vec (remove #{proven} versions))))))
        (when on-note (on-note note))
        (changed! image)
        note))))

(defn- recover-from-fall! [{:keys [state start! on-fatal on-note] :as image} running reason]
  (locking state
    (if-not (and (identical? (:link running) (get-in @state [:running :link])) (not (:closed? @state)))
      (:note @state)
      (let [detail (last (remove str/blank? (str/split-lines @(:errors running))))
            reason (str (if (string? reason) reason "the live process stopped") (when detail (str ". " detail)))
            now (System/nanoTime)
            falls (conj (filterv #(< (- now %) 20000000000) (:falls @state)) now)]
        (stop-image! image)
        (swap! state assoc :falls falls)
        (let [note (or (drop-unproven! image reason)
                       (str "Parensail's live code restarted: " reason))]
          (swap! state assoc :note note)
          (when on-note (on-note note))
          (cond
            (and start! (>= (count falls) crash-limit)) (on-fatal (str "The live interface keeps stopping: " reason
                                                                       ". Start with --clean to ignore saved changes."))
            start! (try (run-or-release! image)
                        (catch clojure.lang.ExceptionInfo e (on-fatal (ex-message e)))))
          note)))))

(defn- fallen!
  "Handles an image process that ended or hung. Returns the note for the user."
  [image running reason]
  ;; The end of the process interrupts the calls that it was waiting for.
  (completely #(recover-from-fall! image running reason)))

(defn- current!
  "The running process. One that ended unnoticed is handled as a fall first, so
  that a change that broke it does not simply start again."
  [{:keys [state] :as image}]
  (let [{:keys [running]} @state]
    (when (and running (link/closed? (:link running))) (fallen! image running "the live process stopped")))
  (running! image))

(defn- released [name]
  (try (:source (introspection/source name)) (catch clojure.lang.ExceptionInfo _ nil)))

(defn- switch-to!
  "Makes the running image match entries without a restart where possible."
  [{:keys [state] :as image} before entries restart?]
  (let [link (get-in @state [:running :link])
        sources (fn [entries] (into {} (map (juxt :name :source)) entries))
        old (sources before) new (sources entries)]
    (when (and link (not (link/closed? link)))
      (try
        (when restart? (fail "restart"))
        (doseq [name (remove new (keys old))]
          (within trial-ms "late" #(if-let [source (released name)]
                                     (link/call! link :define name source)
                                     (link/call! link :undefine name))))
        (doseq [{:keys [name source]} entries :when (not= source (old name))]
          (within trial-ms "late" #(link/call! link :define name source)))
        (catch clojure.lang.ExceptionInfo _
          (stop-image! image)
          ;; A client without an interface starts the next process when needed.
          (if (:start! image) (run-or-release! image) (swap! state assoc :evaluated? false)))))
    (changed! image)))

(defn- roll-back!
  "Restores the last proven definitions in a new process, because a thread of
  the broken change could still run in this one."
  [{:keys [state on-note] :as image} reason]
  (completely
   #(locking state
      (let [{:keys [entries]} @state]
        (when-let [note (drop-unproven! image reason)]
          (when on-note (on-note note))
          (switch-to! image entries (:entries @state) true)
          note)))))

(defn recover!
  "The person asked for a restart: with the :last proven definitions, or :release."
  [{:keys [state on-note] :as image} choice]
  (locking state
    ;; The old process counts as changed until it has gone.
    (when (modified? image) (swap! state assoc :evaluated? true))
    (let [{:keys [entries proven]} @state
          target (if (= choice :release) [] proven)
          note (if (= entries target) "Restarted Parensail's live code."
                   (if (= choice :release) "Running the release without live changes. (live :undo) brings them back."
                       "Returned to the last version that completed a turn. (live :undo) brings the change back."))]
      (stop-image! image)
      (swap! state #(cond-> (assoc % :entries target :proven target :falls [])
                      (not= entries target) (update :versions conj entries)))
      (when on-note (on-note note))
      (when (:start! image) (run-or-release! image))
      (changed! image))))

(defn person-present! [{:keys [state]}]
  (when (pos? (:unattended @state 0)) (swap! state assoc :unattended 0)))

(defn- spend!
  "Counts model requests of changed code, so that a runaway loop cannot continue
  for long without the person."
  [{:keys [state confirm-continue!] :as image}]
  (when (modified? image)
    (let [n (:unattended (swap! state update :unattended (fnil inc 0)))]
      (when (> n (if confirm-continue! attended-requests unattended-requests))
        (if (and confirm-continue! (confirm-continue! (dec n)))
          (person-present! image)
          (fail (str "Changed live code reached its limit of " (dec n) " model requests.")))))))

(defn redefine! [{:keys [state] :as image} name source]
  (check-definition! name source)
  (current! image)
  (locking state
    (let [{:keys [entries]} @state
          entry {:name name :source source :base (base name)}
          updated (put entries entry)]
      (when (= entries updated) (fail "The definition did not change."))
      (when (> (count updated) entry-limit) (fail (str "An image can hold up to " entry-limit " definitions.")))
      (try-out! updated)
      (let [{:keys [link]} (running! image)
            {:keys [evaluated?]} @state]
        ;; The source runs as it loads, so the process counts as changed before
        ;; that, and stays so if the definition fails.
        (swap! state assoc :evaluated? true)
        (within trial-ms "The live image did not accept the definition." #(link/call! link :define name source))
        (swap! state #(-> % (assoc :entries updated :evaluated? evaluated?) (dissoc :note) (update :versions conj entries)))
        (changed! image)
        {:live name :undo (count (:versions @state)) :saved? false}))))

(defn evaluate! [{:keys [state] :as image} code]
  (when-not (and (string? code) (not (str/blank? code))) (fail "Supply Clojure code as text."))
  (let [{:keys [link]} (current! image)]
    (swap! state assoc :evaluated? true)
    (changed! image)
    (link/call! link :eval code)))

(defn- replace-all! [{:keys [state active on-note] :as image} entries versions]
  (try-out! entries)
  (let [{before :entries} @state
        ;; Only a new process is free of the replaced code and its threads. It
        ;; would end a running turn, so then the process still counts as changed.
        restart? (nil? @active)]
    ;; These definitions passed the trial, and the person chose them. A later
    ;; failure must not bring back what they replaced.
    (swap! state assoc :entries entries :proven entries :versions versions :evaluated? true)
    (when (and restart? on-note)
      (on-note (if (seq entries) "Restarted with the previous live changes." "Running the release without live changes.")))
    (switch-to! image before entries restart?)
    (status image)))

(defn rollback! [{:keys [state active] :as image}]
  (completely
   #(locking state
      (let [{:keys [versions evaluated? entries]} @state]
        (cond
          (seq versions) (replace-all! image (peek versions) (pop versions))
          (and evaluated? @active) (fail "Evaluated code stays until a restart. The user can run (live :reset) after this turn.")
          ;; A definition that failed to load also leaves code behind.
          evaluated? (replace-all! image entries versions)
          :else (fail "No live change to undo."))))))

(defn reset! [{:keys [state] :as image}]
  (completely
   #(locking state
      (let [{:keys [entries versions]} @state]
        (replace-all! image [] (cond-> versions (seq entries) (conj entries)))))))

(defn save!
  "Keeps the definitions for later sessions. confirm receives the exact text."
  [{:keys [state storage] :as image} confirm]
  (let [{:keys [entries saved revision problem]} @state]
    (when problem (fail problem))
    (when (= entries saved) (fail "No unsaved definitions."))
    (confirm {:save-definitions (if (seq entries) (str/join "\n\n" (map :source entries)) "Restore the release")})
    (locking state
      (when-not (= entries (:entries @state)) (fail "The definitions changed before the save. Review them and save again."))
      (try-out! entries)
      (let [record (store/save! storage revision entries saved)]
        (swap! state assoc :revision (:revision record) :saved entries)
        (changed! image)
        (status image)))))

;; Turns

(defn- plain-params [params]
  (-> params
      (select-keys [:workspace :model :git? :read-only? :helpers :read-paths :restarted? :guidance :unattended? :interrupted? :shared?
                    :executables :session-id :history? :turn-limit :mode :scratch-origin :context])
      (assoc :operations (update-vals (:operations params) #(select-keys % [:usage]))
             :functions (into (sorted-map) (update-vals (:functions params) #(select-keys % [:usage]))))))

(defn- inlet
  "The core's side of a conversation that the image sends. :receive! keeps a
  change, and :messages applies what arrived and returns the core's own copy."
  [image known-image? before]
  (let [state (atom {:messages before :changes []})
        accept #(restore image known-image? %)]
    {:receive! (fn [change] (swap! state update :changes conj change))
     :messages (fn []
                 (locking state
                   (let [{:keys [changes]} @state
                         messages (reduce #(transfer/apply-change %1 %2 accept) (:messages @state) changes)]
                     (swap! state #(-> % (assoc :messages messages) (update :changes subvec (count changes))))
                     messages)))}))

(defn- start-facts?
  "Whether this is what `parensail.agent.loop/send!` tells about the start of a request.
  The core saves it with the chat."
  [facts]
  (and (map? facts)
       (every? (fn [fact]
                 (or (nil? fact)
                     (and (map? fact) (= #{:system :description} (set (keys fact)))
                          (every? #(and (string? %) (< (count %) 1000000)) (vals fact)))))
               (map facts [:start :told]))))

(defn- turn-calls [image {:keys [complete evaluate on-request compact checkpoint!]} request transcript strict?]
  {:request (:receive! request)
   :transcript (:receive! transcript)
   :complete (fn [tool]
               (spend! image)
               (let [reply (keep-native! image (complete tool ((:messages request))))]
                 (first (transfer/pack [reply]))))
   :evaluate (fn [code title & [wait]]
               (when-not (and (string? code) (or (nil? title) (string? title)) (or (nil? wait) (int? wait))) (fail "Invalid cell."))
               (evaluate code title wait))
   :on-request (fn [facts]
                 (when-not (start-facts? facts) (fail "Invalid start of a request."))
                 (when on-request (on-request facts))
                 nil)
   :compact (or compact (constantly nil))
   :checkpoint (fn []
                 (checkpoint! (check-transcript! ((:messages transcript)) strict?))
                 nil)})

(def ^:private loop-ms
  "How long the loop can work by itself. Between two calls of the core it only puts
  messages together, so one that takes this long goes in circles or waits for nothing."
  (* 5 60 1000))

(defn- tracked
  "The calls of a turn. The atom work then knows how many are :open, and :since when
  the loop works by itself."
  [work calls]
  (update-vals calls
               (fn [f]
                 (fn [& args]
                   (swap! work update :open inc)
                   (try (apply f args)
                        (finally (swap! work #(-> % (update :open dec) (assoc :since (System/nanoTime))))))))))

(defn- while-it-works
  "Runs a turn, and ends it when the loop works by itself for loop-ms."
  [work run!]
  (let [caller (Thread/currentThread)
        state (atom :running)
        idle? #(let [{:keys [open since]} @work]
                 (and (zero? open) (> (- (System/nanoTime) since) (* 1000000 (long loop-ms)))))]
    (Thread/startVirtualThread
     (fn []
       (loop []
         (Thread/sleep (long (min 1000 loop-ms)))
         (locking state
           (when (and (= :running @state) (idle?))
             (clojure.core/reset! state :hung)
             (.interrupt caller)))
         (when (= :running @state) (recur)))))
    (try (run!)
         (catch InterruptedException e
           (throw (if (= :hung @state)
                    (ex-info (str "The agent loop did nothing for " (quot loop-ms 60000) " minutes, so I ended this turn.") {:defect true})
                    e)))
         (finally
           (locking state
             ;; The turn can end in the moment in which it is given up.
             (when (= :hung @state) (Thread/interrupted))
             (clojure.core/reset! state :over))))))

(defn run-turn!
  "Runs one turn of the loop in the image, with the core's functions of params.
  If a changed loop breaks or hangs, restores the last definitions that worked."
  [{:keys [state active natives] :as image} params messages prompt]
  (let [messages (mapv (partial keep-native! image) messages)
        [request transcript] (repeatedly 2 #(inlet image (:known-image? params) (into [nil] messages)))
        ;; An older journal may not meet the rules. It must stay usable.
        strict? (transcript? (into [{:role "system"}] messages))
        {:keys [link] :as running} (current! image)
        started (:entries @state)
        note (:note @state)
        work (atom {:open 0 :since (System/nanoTime)})]
    (try
      (clojure.core/reset! active (tracked work (turn-calls image params request transcript strict?)))
      (send-messages! link messages)
      (while-it-works work #(link/call! link :turn (assoc (plain-params params) :live-note note) prompt))
      (let [completed (check-transcript! ((:messages transcript)) strict?)]
        (when-not (and (= "system" (:role (first completed))) (= "assistant" (:role (peek completed))))
          (throw (ex-info "The agent loop returned an incomplete turn." {:defect true})))
        ;; A turn that ends with the definitions that it started with proves them.
        (swap! state #(cond-> (dissoc % :note) (= started (:entries %)) (assoc :proven started)))
        (swap! natives select-keys (keep transfer/reference completed))
        completed)
      (catch clojure.lang.ExceptionInfo e
        (let [{:keys [defect closed]} (ex-data e)
              note (cond closed (fallen! image running nil)
                         defect (roll-back! image (ex-message e)))]
          (throw (if note (ex-info note {:rolled-back true} e) e))))
      (finally (clojure.core/reset! active nil)))))

(defn- forward [active op]
  (fn [& args]
    (if-let [f (get @active op)]
      (apply f args)
      (fail "No turn is running."))))

(defn rewire
  "The same image with the interface functions of the code that is loaded now."
  [{:keys [active] :as image} {:keys [calls tells] :as interface}]
  (let [self (promise)]
    @(doto self
       (deliver
        (merge
         (select-keys image [:storage :active :natives :state])
         (select-keys interface [:start! :on-note :show-note! :on-change :on-fatal :confirm-continue!])
         {:options {:calls (into (or calls {})
                                 (for [[op name] {:complete :complete :cell :evaluate :on-request :on-request
                                                  :compact :compact :checkpoint :checkpoint}]
                                   [op (forward active name)]))
                    :updates (into {} (for [op [:request :transcript]]
                                        ;; What arrives after the end of its turn has no use.
                                        [op (fn [change] (when-let [receive! (get @active op)] (receive! change)))]))
                    :tells (assoc tells :defect
                                  (fn [text]
                                    (Thread/startVirtualThread
                                     #(when (roll-back! @self (str text))
                                        (when-let [show! (:show-note! @self)] (show!))))
                                    nil))}})))))

(defn- divide
  "Definitions by whether the release still has the text that they replaced. The
  author of the others has not seen the new text, so they must not undo it."
  [entries]
  (let [{current true stale false} (group-by #(= (:base %) (base (:name %))) entries)]
    [(vec current) stale]))

(defn open
  "Prepares an image. Its process starts with the first use, or with start!.
  An interactive client adds the :calls and :tells of its interface. :start! gets
  the link of each new process. :on-note receives text for the next one to show,
  and nil when the user has seen it. :show-note! shows it in the running one.
  :on-change receives the status after a change, :on-fatal a reason to give up."
  [settings & [interface]]
  (let [storage (select-keys settings [:state-dir :no-history])
        loaded (if (:clean settings)
                 {:entries []}
                 (try (store/load-profile storage)
                      (catch clojure.lang.ExceptionInfo e {:entries [] :problem (ex-message e)})))
        [entries stale] (divide (:entries loaded))]
    (rewire {:storage storage :active (atom nil) :natives (atom {})
             :state (atom {:entries entries :proven [] :saved (vec (:entries loaded)) :versions [] :stale stale
                           :revision (:revision loaded) :problem (:problem loaded)})}
            interface)))

(defn try-release!
  "Runs the test turn in a process of the release that is installed now."
  [{:keys [state]}]
  (try-out! (first (divide (:entries @state)))))

(defn update!
  "Replaces the running process with one of the release that is installed now."
  [{:keys [state on-note] :as image} note]
  (completely
   #(locking state
      (let [[entries stale] (divide (:entries @state))]
        (stop-image! image)
        (swap! state assoc :entries entries :proven entries :versions [] :stale stale :evaluated? false :falls [])
        (when on-note (on-note note))
        (run-or-release! image)
        (changed! image)))))

(defn close! [{:keys [state] :as image}]
  (when image
    (locking state
      (swap! state assoc :closed? true)
      (stop-image! image))))
