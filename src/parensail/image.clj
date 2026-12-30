(ns parensail.image
  "The core's side of the live image: its process, its definitions and its
  recovery. Every definition arrives through this namespace, so the core knows
  exactly how the running image differs from the release."
  (:refer-clojure :exclude [reset!])
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.image.life :as life]
            [parensail.image.store :as store]
            [parensail.agent.introspection :as introspection]
            [parensail.protocol.link :as link]
            [parensail.workspace.process :as process]
            [parensail.security.sandbox :as sandbox]
            [parensail.protocol.transfer :as transfer])
  (:import [java.io InputStream]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def ^:private crash-limit 3)
;; Requests that changed code can send without a sign of the person.
(def ^:private attended-requests 200)
(def ^:private unattended-requests 1000)
(def ^:private source-limit 48000)
(def ^:private entry-limit 200)

(defn- fail [text] (throw (ex-info text {})))

(defn- last-output
  "Keeps the end of what a process writes to its error stream. :complete is delivered
  when that stream ends."
  [^InputStream stream]
  (let [tail (atom "") complete (promise)]
    (Thread/startVirtualThread
     #(try (let [buffer (byte-array 2048)]
             (loop []
               (let [n (.read stream buffer)]
                 (when (pos? n)
                   (swap! tail (fn [s] (let [s (str s (String. buffer 0 n))] (subs s (max 0 (- (count s) 8000))))))
                   (recur)))))
           (catch java.io.IOException _)
           (finally (deliver complete true))))
    {:tail tail :complete complete}))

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

(defn- ending
  "Why the link to a process has closed: its :text in a few words, and :errors with
  all that the process wrote about it."
  [^Process proc {:keys [tail complete]} life]
  (if-let [verdict (:verdict @life)]
    {:text (life/explain @life verdict) :verdict verdict :errors ""}
    ;; The link closes with the process, which then only has to be collected. One that
    ;; has closed its output and goes on has no exit code.
    (let [ended? (-> (.onExit proc) (.thenApply (constantly true)) (.completeOnTimeout false 1 TimeUnit/SECONDS) .join)]
      (when ended? (deref complete 1000 nil))
      {:text (if ended? (str "it ended with exit code " (.exitValue proc)) "it closed its connection")
       :errors (str/trim @tail)})))

(defn- why
  "The end of a process in one line."
  [{:keys [ended]}]
  (let [{:keys [text errors]} (if ended @ended {:text "the live process stopped"})
        detail (last (remove str/blank? (str/split-lines (str errors))))]
    (str text (when detail (str ". " detail)))))

(defn- watch-life!
  "Gives up on a process by closing its link. That ends every call to it at once."
  [life link conditions]
  (Thread/startVirtualThread
   (fn []
     (loop [before (System/nanoTime)]
       (Thread/sleep 1000)
       (let [now (System/nanoTime)
             ;; This process can have been paused too. Then it could not see any sign.
             current (swap! life life/passed (min 2000 (quot (- now before) 1000000)))]
         (when-not (link/closed? link)
           (if-let [verdict (life/verdict current (conditions))]
             (do (swap! life assoc :verdict verdict)
                 (link/close! link))
             (recur now))))))))

(defn- spawn!
  "Starts one image process with definitions loaded. Returns it with its :link.
  Calls :on-end with the process if it ends without :stop!. :changed? tells whether
  it runs changed code by now. In a :trial? nobody else can bring it further.
  :on-process gets the process before it loads anything, and :on-failed is called if it
  has ended without loading everything. :on-stage gets each stage of the start, and must
  only store it."
  [definitions options {:keys [on-end changed? trial? on-process on-failed on-stage]}]
  (let [proc (launch!)
        errors (last-output (.getErrorStream proc))
        life (atom life/begin)
        stopping? (volatile! false)
        ended (promise)
        ;; The running process, or nil if it did not start.
        started (promise)
        peer (link/open (.getInputStream proc) (.getOutputStream proc)
                        (-> options
                            (update :updates assoc
                                    :alive (fn [sign] (swap! life life/sign sign))
                                    :stage (fn [text]
                                             (swap! life life/stage text)
                                             (when on-stage (on-stage text))))
                            (assoc :on-close
                                   (fn [_]
                                     (Thread/startVirtualThread
                                      #(do (deliver ended (ending proc errors life))
                                           (when-let [running (and (not @stopping?) @started)] (on-end running))))))))
        peer (assoc peer ::conversation (transfer/outlet peer :messages []))
        stop! (fn [] (vreset! stopping? true) (link/close! peer) (process/terminate! proc))
        running {:link peer :process proc :life life :ended ended :stop! stop!}]
    (watch-life! life peer (fn [] {:changed? (or (some? (seq definitions)) (changed?))
                                   :awaited? (or trial? (not (:open? @life)))}))
    (try
      (when on-process (on-process running))
      (link/call! peer :boot definitions)
      (swap! life assoc :stage nil)
      (deliver started running)
      running
      (catch Throwable e
        (when (:closed (ex-data e)) @ended)
        (deliver started nil)
        (stop!)
        (when on-failed (on-failed))
        (throw (if (:closed (ex-data e))
                 (let [{:keys [text errors]} @ended]
                   (ex-info (str "The live image did not start: " text (when (seq errors) (str "\n" errors))) {}))
                 e))))))

(defn- opened!
  "The process has reached its last stage. From now on it can wait for a person."
  [{:keys [life]}]
  (swap! life assoc :open? true :stage nil))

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

(defn- in-trial
  "Calls the image of a trial. If that ends meanwhile, throws problem with the reason."
  [{:keys [link] :as running} problem op & args]
  (try (apply link/call! link op args)
       (catch clojure.lang.ExceptionInfo e
         (throw (if (:closed (ex-data e)) (ex-info (str problem " The reason: " (why running) ".") {}) e)))))

(defn- trial-turn! [running script]
  (in-trial running "The changed agent loop did not finish a test turn."
            :turn {:workspace "/trial" :model "trial" :operations {}} trial-prompt)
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
   :policy {:mode :workspace :rules {} :saved {} :session {:rules [] :alike #{}}} :paths [] :settings {:workspace "/trial"}
   :meter {} :skills {} :sources [] :web-results [] :functions {} :jobs {} :windows {} :build {:mode :installed}
   :live {:definitions [] :saved? true :undo 0}})

(defn- await!
  "Waits until ready? holds for the script, which changes with each event of the image.
  The end of the image ends the wait, also when the image has nothing left to do."
  [{:keys [link] :as running} script ready? problem]
  (let [events (LinkedBlockingQueue.)]
    (add-watch script ::await (fn [& _] (.offer events true)))
    (try
      (loop []
        (let [ended? (link/closed? link)]
          (cond (:defect @script) (fail (str "The changed terminal failed: " (:defect @script)))
                (ready?) true
                ended? (fail (str problem " The reason: " (why running) "."))
                :else (do (.take events) (recur)))))
      (finally (remove-watch script ::await)))))

(defn- trial-interface! [{peer :link :as running} script]
  (let [plain (fn [{:keys [rows]}] (str/replace (str/join "\n" rows) #"\u001b\[[0-9;:]*m" ""))
        shows? (fn [text] #(some-> (:frame @script) plain (str/includes? text)))
        await! (partial await! running script)
        draft "draft 7312"]
    (link/tell! peer :session trial-view)
    (in-trial running "The changed terminal did not start." :start {})
    (swap! (:life running) assoc :stage nil)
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

(defn- closable!
  "Lets close! end a process that is still starting or in its trial."
  [{:keys [state]} {:keys [stop!]}]
  (when (:closed? (swap! state assoc :starting stop!)) (stop!)))

(defn- settled!
  "The start or the trial is over. Later, another program can have the number of its process."
  [{:keys [state]}]
  (swap! state dissoc :starting))

(defn- try-out! [image definitions]
  (let [script (atom {})
        peer (promise)
        {:keys [link stop!] :as running}
        (spawn! definitions (merge-with into (trial-options script) (interface-options script peer))
                {:on-end (fn [_] (swap! script assoc :ended? true)) :changed? (constantly true) :trial? true
                 :on-process #(closable! image %) :on-failed #(settled! image)})]
    (deliver peer link)
    (try (trial-turn! running script)
         (trial-interface! running script)
         (finally (stop!) (settled! image)))))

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

(defn- running! [{:keys [state options start! on-start on-stage] :as image}]
  (locking state
    (when (:closed? @state) (fail "The session is closed."))
    (let [{:keys [running entries joining]} @state
          ;; The release, while the changes start beside it.
          entries (if joining [] entries)]
      (if (and running (not (link/closed? (:link running))))
        running
        (let [_ (stop-image! image)
              _ (when on-start (on-start))
              started (spawn! entries options {:on-end #(fallen! image %) :changed? #(and (not (:joining @state)) (modified? image))
                                               :on-process #(closable! image %) :on-failed #(settled! image) :on-stage on-stage})]
          (swap! state assoc :running started :evaluated? false)
          (when start!
            (try (start! (:link started))
                 (catch Throwable e
                   (stop-image! image)
                   (settled! image)
                   (throw (if (:closed (ex-data e))
                            (ex-info (str "The live interface did not start: " (why started)) {})
                            e)))))
          (opened! started)
          (settled! image)
          started)))))

(defn- leave-changes!
  "Stops the changed process that was to take over from the release. Returns whether
  there was one."
  [{:keys [state]}]
  (let [[{:keys [joining]}] (swap-vals! state dissoc :joining)]
    (when-let [stop! (some-> joining deref :stop!)] (stop!))
    (some? joining)))

(defn- set-aside!
  "Goes on with the release, because the changes do not work. The person can bring them
  back."
  [{:keys [state start! on-note show-note! on-fatal] :as image} reason]
  (locking state
    (let [{:keys [entries closed? running]} @state]
      (when-not closed?
        (leave-changes! image)
        (swap! state #(-> % (assoc :entries [] :proven [] :falls []) (update :versions conj entries)))
        (when on-note (on-note (str "Running the release, because the live changes do not work: " reason
                                    "\n(live :undo) brings them back.")))
        (changed! image)
        (if (and running (not (link/closed? (:link running))))
          (when show-note! (show-note!))
          (when start!
            (try (running! image)
                 (catch clojure.lang.ExceptionInfo e (on-fatal (ex-message e))))))))))

(defn- rests?
  "Whether another process can take over from the running one without a loss."
  [{:keys [state active]}]
  (let [link (get-in @state [:running :link])]
    (boolean (and link (nil? @active)
                  (try (when (link/call! link :rests?)
                         ;; What it has drawn, with the draft, arrives before the answer.
                         (link/settle! link)
                         true)
                       (catch clojure.lang.ExceptionInfo _ false))))))

(defn- take-over!
  "Lets the changed process beside the release take its place, if nothing runs. Returns
  whether it did."
  [{:keys [state start! hold!] :as image} joining beside]
  (locking state
    (when (identical? joining (:joining @state))
      ;; Keys wait from here on, so that the draft is complete.
      (when hold! (hold! true))
      (if-not (rests? image)
        (do (when hold! (hold! false)) false)
        (let [{:keys [running]} @state]
          (swap! state #(-> % (dissoc :joining) (assoc :running beside :evaluated? false)))
          ((:stop! running))
          (swap! (:life beside) assoc :open? false :resting 0)
          (try (start! (:link beside))
               (opened! beside)
               (catch Throwable e
                 (stop-image! image)
                 (set-aside! image (if (:closed (ex-data e)) (why beside) (ex-message e)))))
          true)))))

(defn- join!
  "Starts a process with the changes beside the release, and gives it the interface
  between two turns."
  [{:keys [state options] :as image} joining]
  (let [mine? #(and (identical? joining (:joining @state)) (not (:closed? @state)))]
    (try
      (let [beside (spawn! (:entries @state) options
                           {:on-end #(fallen! image %) :changed? (constantly true)
                            :on-process (fn [{:keys [stop!]}]
                                          (clojure.core/reset! joining {:stop! stop!})
                                          (when-not (mine?) (stop!)))})]
        ;; It waits for the end of a turn, which can take hours.
        (opened! beside)
        (loop []
          (cond (not (mine?)) ((:stop! beside))
                (link/closed? (:link beside)) (fail (why beside))
                (and (rests? image) (take-over! image joining beside)) nil
                :else (do (Thread/sleep 250) (recur)))))
      (catch Throwable e
        (when (mine?) (set-aside! image (ex-message e)))))))

(defn- open-interface!
  "The person gets the interface of the release at once. Changes of an earlier session or
  process start beside it and take over when they can."
  [{:keys [state start!] :as image}]
  (locking state
    (leave-changes! image)
    (if (and start! (seq (:entries @state)))
      (let [joining (atom nil)]
        (swap! state assoc :joining joining)
        (running! image)
        (Thread/startVirtualThread #(join! image joining)))
      (running! image))))

(defn start! [image]
  (open-interface! image)
  nil)

(defn- drop-unproven!
  "Returns to the definitions of the last complete turn. Returns a note, or nil
  if the running image had no newer change."
  [{:keys [state on-note] :as image} reason]
  (let [{:keys [entries proven evaluated? joining]} @state]
    (when (and (not joining) (or evaluated? (not= entries proven)))
      (let [lost (remove (set proven) entries)
            note (str "Live change rolled back" (when (seq lost) (str " (" (str/join ", " (map :name lost)) ")")) ": " reason)]
        ;; Until a new process runs, code of the old one can still act.
        (swap! state #(-> % (assoc :entries proven :evaluated? true :note note)
                          (update :versions (fn [versions] (vec (remove #{proven} versions))))))
        (when on-note (on-note note))
        (changed! image)
        note))))

(def ^:private crash-window-nanos 20000000000)
(def ^:private change-window-nanos
  "Changes that worked once can fail much more slowly, for example when they stop drawing."
  300000000000)

(defn- recover-from-fall! [{:keys [state start! on-fatal on-note] :as image} running]
  (locking state
    (if-not (and (identical? (:link running) (get-in @state [:running :link])) (not (:closed? @state)))
      (:note @state)
      (let [reason (why running)
            now (System/nanoTime)
            {:keys [falls]} (swap! state update :falls #(conj (filterv (fn [fall] (< (- now fall) change-window-nanos)) %) now))
            crashes (count (filter #(< (- now %) crash-window-nanos) falls))]
        (stop-image! image)
        (let [note (or (drop-unproven! image reason)
                       (str "Parensail's live code restarted: " reason))]
          (swap! state assoc :note note)
          (when on-note (on-note note))
          (when start!
            (let [{:keys [joining entries]} @state]
              (cond
                ;; The release has ended. The changes still start beside the next one.
                (and joining (< crashes crash-limit)) (try (running! image) (catch clojure.lang.ExceptionInfo e (on-fatal (ex-message e))))
                (and (not joining) (seq entries) (>= (count falls) crash-limit)) (set-aside! image reason)
                (>= crashes crash-limit) (on-fatal (str "The live interface keeps stopping: " reason))
                :else (try (open-interface! image)
                           (catch clojure.lang.ExceptionInfo e (on-fatal (ex-message e)))))))
          note)))))

(defn- fallen!
  "Handles an image process that has ended. Returns the note for the user."
  [image running]
  ;; The end of the process interrupts the calls that it was waiting for.
  (completely #(recover-from-fall! image running)))

(defn- current!
  "The running process. One that ended unnoticed is handled as a fall first, so
  that a change that broke it does not simply start again."
  [{:keys [state] :as image}]
  (let [{:keys [running]} @state]
    (when (and running (link/closed? (:link running))) (fallen! image running)))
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
          (if-let [source (released name)]
            (link/call! link :define name source)
            (link/call! link :undefine name)))
        (doseq [{:keys [name source]} entries :when (not= source (old name))]
          (link/call! link :define name source))
        (catch clojure.lang.ExceptionInfo _
          (stop-image! image)
          ;; A client without an interface starts the next process when needed.
          (if (:start! image)
            (try (running! image) (catch clojure.lang.ExceptionInfo _ (open-interface! image)))
            (swap! state assoc :evaluated? false)))))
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
    (leave-changes! image)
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
      (when (:start! image) (open-interface! image))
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

(defn- check-joined!
  "A change of the release would be lost when the changed process takes over."
  [{:keys [state]}]
  (when (:joining @state)
    (fail "The saved live changes have not taken over yet. They do that when this turn ends. Change live code after that.")))

(defn redefine! [{:keys [state] :as image} name source]
  (check-definition! name source)
  (check-joined! image)
  (current! image)
  (locking state
    (let [{:keys [entries]} @state
          entry {:name name :source source :base (base name)}
          updated (put entries entry)]
      (when (= entries updated) (fail "The definition did not change."))
      (when (> (count updated) entry-limit) (fail (str "An image can hold up to " entry-limit " definitions.")))
      (try-out! image updated)
      (let [{:keys [link] :as running} (running! image)
            {:keys [evaluated?]} @state]
        ;; The source runs as it loads, so the process counts as changed before
        ;; that, and stays so if the definition fails.
        (swap! state assoc :evaluated? true)
        (try (link/call! link :define name source)
             (catch clojure.lang.ExceptionInfo e
               (throw (if (:closed (ex-data e))
                        (ex-info (str "The live image did not accept the definition: " (why running)) {})
                        e))))
        (swap! state #(-> % (assoc :entries updated :evaluated? evaluated?) (dissoc :note) (update :versions conj entries)))
        (changed! image)
        {:live name :undo (count (:versions @state)) :saved? false}))))

(defn evaluate! [{:keys [state] :as image} code]
  (when-not (and (string? code) (not (str/blank? code))) (fail "Supply Clojure code as text."))
  (check-joined! image)
  (let [{:keys [link]} (current! image)]
    (swap! state assoc :evaluated? true)
    (changed! image)
    (link/call! link :eval code)))

(defn- replace-all! [{:keys [state active on-note] :as image} entries versions]
  (try-out! image entries)
  (let [;; The release has none of the changes that were to join it.
        before (if (leave-changes! image) [] (:entries @state))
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
      (try-out! image entries)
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

(defn run-turn!
  "Runs one turn of the loop in the image, with the core's functions of params.
  If a changed loop breaks or hangs, restores the last definitions that worked."
  [{:keys [state active natives] :as image} params messages prompt]
  (let [messages (mapv (partial keep-native! image) messages)
        [request transcript] (repeatedly 2 #(inlet image (:known-image? params) (into [nil] messages)))
        ;; An older journal may not meet the rules. It must stay usable.
        strict? (transcript? (into [{:role "system"}] messages))
        {:keys [link] :as running} (current! image)
        ;; A turn of the release says nothing about the changes that wait beside it.
        started (when-not (:joining @state) (:entries @state))
        note (:note @state)]
    (try
      (clojure.core/reset! active (turn-calls image params request transcript strict?))
      (send-messages! link messages)
      (link/call! link :turn (assoc (plain-params params) :live-note note) prompt)
      (let [completed (check-transcript! ((:messages transcript)) strict?)]
        (when-not (and (= "system" (:role (first completed))) (= "assistant" (:role (peek completed))))
          (throw (ex-info "The agent loop returned an incomplete turn." {:defect true})))
        ;; A turn that ends with the definitions that it started with proves them.
        (swap! state #(cond-> (dissoc % :note) (= started (:entries %)) (assoc :proven started)))
        (swap! natives select-keys (keep transfer/reference completed))
        completed)
      (catch clojure.lang.ExceptionInfo e
        (let [{:keys [defect closed]} (ex-data e)
              note (cond closed (fallen! image running)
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
         (select-keys interface [:start! :hold! :on-start :on-stage :on-note :show-note! :on-change :on-fatal :confirm-continue!])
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
  :hold! gets true when keys must wait for the next process, and false when not.
  :on-start is called when a process begins to start, and :on-stage gets the stages of
  that. :on-change receives the status after a change, :on-fatal a reason to give up."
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
  [{:keys [state] :as image}]
  (try-out! image (first (divide (:entries @state)))))

(defn update!
  "Replaces the running process with one of the release that is installed now."
  [{:keys [state on-note] :as image} note]
  (completely
   #(locking state
      (let [[entries stale] (divide (:entries @state))]
        (leave-changes! image)
        (stop-image! image)
        (swap! state assoc :entries entries :proven entries :versions [] :stale stale :evaluated? false :falls [])
        (when on-note (on-note note))
        (open-interface! image)
        (changed! image)))))

(defn close! [{:keys [state] :as image}]
  (when image
    ;; A start or a trial has the lock until its process ends.
    (when-let [stop! (:starting (swap! state assoc :closed? true))] (stop!))
    (leave-changes! image)
    (locking state (stop-image! image))))
