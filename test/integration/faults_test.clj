(ns integration.faults-test
  "The promises of test/model/Turn.tla against the real loop. A model service, cells, a
  person and another agent do at random what holds a chat up, and nobody promises to
  answer. Whatever the order, a turn never stands still for long, a stop ends it, and
  each message gets its turn. FAULT_SEEDS=100-400 tries other orders than the usual."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.jobs :as jobs]
            [parensail.protocol.a2a :as a2a]
            [parensail.protocol.a2a.tasks :as tasks]
            [parensail.provider :as provider]
            [parensail.session.core :as session]
            [support.http :as http])
  (:import [java.io IOException]
           [java.lang ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Random]
           [java.util.concurrent Executors ExecutorService RejectedExecutionException]
           [java.util.concurrent.locks ReentrantLock]))

(def ^:private bound-ms
  "Waits for the end of a turn, which the shortened limits bring within 2 seconds of
  their own time. Only a chat that stands still takes this long."
  30000)

(defn- pick [^Random random choices] (nth choices (.nextInt random (count choices))))

(defn- within? [f]
  (let [end (+ (System/nanoTime) (* 1000000 bound-ms))]
    (loop [] (cond (f) true (neg? (- (System/nanoTime) end)) (do (Thread/sleep 20) (recur)) :else false))))

;; The model service

(defn- text [] (http/sse {:choices [{:delta {:content "Done."} :finish_reason "stop"}]} "[DONE]"))

(defn- cell [code]
  (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id (str (random-uuid)) :type "function"
                                              :function {:name "repl" :arguments (json/write-str {:code code :title "Step" :wait 250})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- codes [seconds]
  {:quick "(+ 40 2)"
   :throws "(throw (ex-info \"No.\" {}))"
   :hangs "(Thread/sleep 600000)"
   :deaf "(while true (try (Thread/sleep 50) (catch InterruptedException _)))"
   :floods "(dotimes [_ 20000] (println (.repeat \"x\" 100)))"
   :command (str "(sh \"trap '' TERM INT; sleep " seconds "\")")
   :asks "(host/run \"true\")"
   :asks-in-terminal "(host/run \"/bin/sh\" \"-c\" \"read -r answer; read -r answer < /dev/tty\")"
   :ends-the-repl "(System/exit 3)"})

(defn- responder [kind over codes]
  (case kind
    :text (text)
    :silent (fn [exchange] (http/start! exchange 200 0 {}) @over)
    :signs-of-life (fn [exchange]
                     (http/start! exchange 200 0 {})
                     (try (while (not (realized? over)) (http/write! exchange ": alive\n\n") (Thread/sleep 100))
                          (catch IOException _)))
    :refuses (http/respond 503 {} "")
    :breaks-off (http/respond 200 {} "data: {\"choices\":[{\"delta\":{\"content\":\"Hal")
    (cell (codes kind))))

;; The chat, as the terminal runs it: one lane for the turns

(defn- say! [{:keys [log]} & words] (swap! log conj (str/join " " words)))

(defn- on-lane! [{:keys [turn] :as world} what work]
  (try
    (.execute ^ExecutorService (:lane @(:chat world))
              (fn []
                (let [now {:id (random-uuid) :what what :thread (Thread/currentThread)}]
                  (reset! turn now)
                  (try (work)
                       (catch Throwable e (say! world "  " what "ended:" (or (ex-message e) (class e))))
                       (finally (locking turn (reset! turn nil) (Thread/interrupted)))))))
    ;; The chat has just been closed.
    (catch RejectedExecutionException _)))

(defn- approve
  "One question at a time has the terminal. The person may never answer."
  [{:keys [^ReentrantLock asking shown]} _]
  (.lockInterruptibly asking)
  (let [answer (promise)]
    (try (reset! shown answer) @answer
         (finally (reset! shown nil) (.unlock asking)))))

(defn- open! [{:keys [settings chat] :as world} resume]
  (let [opened (promise)
        event! (fn event! [{:keys [type id wake?]}]
                 (case type
                   :peer-message (on-lane! world "message" #(session/receive! @opened id (constantly false)))
                   :job-ready (when wake? (on-lane! world "news" #(session/wake! @opened)))
                   nil))
        settings (assoc settings :event! event! :approve (partial approve world) :resume resume)
        post (a2a/open settings event!)
        s (session/open-session (assoc settings :post post))]
    (reset! chat {:s s :post post :event! event! :lane (Executors/newSingleThreadExecutor)})
    (deliver opened s)
    (a2a/serve! post s)
    ;; The terminal asks for both when it connects.
    (run! #(event! {:type :job-ready :id % :wake? true}) (jobs/ready (:background s)))
    (run! #(event! {:type :peer-message :id %}) (a2a/waiting post))))

(defn- close! [{:keys [chat problems]}]
  (let [{:keys [s post ^ExecutorService lane]} @chat
        closed (future ((:close! post)) (.shutdownNow lane) ((:close! s)))]
    (when (= ::late (deref closed bound-ms ::late)) (swap! problems conj "The chat did not close."))
    (:id s)))

;; What the person and another agent do

(defn- act! [{:keys [chat turn shown problems notes] :as world} action ^Random random]
  (say! world (name action))
  (let [{:keys [s post]} @chat]
    (case action
      :prompt (on-lane! world "prompt" #(session/prompt! s "Go on."))
      :stop (when-let [{:keys [id what]} (locking turn (when-let [{:keys [^Thread thread] :as now} @turn] (.interrupt thread) now))]
              (when-not (within? #(not= id (:id @turn))) (swap! problems conj (str "A stop did not end the turn: " what))))
      :answer (some-> @shown (deliver (.nextBoolean random)))
      :message (let [current @(:chat post)
                     {:keys [task]} (tasks/accept! (:inbox current) "program" {:message-id (str (random-uuid)) :text "How far are you?" :chain 1})]
                 (#'a2a/accepted! post current task))
      :note (let [{:keys [inbox] :as current} @(:chat post)]
              (tasks/attention! inbox {:minutes 0.005})
              (let [{:keys [task]} (tasks/accept! inbox "program" {:message-id (str (random-uuid)) :text "It is done." :chain 1 :kind "know"})]
                (swap! notes conj (:id task))
                (#'a2a/accepted! post current task)))
      ;; An empty chat has nothing to go on with. Another one opens, and its notes are gone.
      :restart (let [saved? (seq (:messages @(:state s))), id (close! world)]
                 (when-not saved? (reset! notes []))
                 (open! world (when saved? id)))
      :pause nil)))

(defn- watch!
  "Notes a turn that shows no change for too long. Returns a function that ends this."
  [{:keys [chat turn problems]}]
  (let [running? (atom true)]
    (Thread/startVirtualThread
     (fn []
       (loop [before nil, since (System/nanoTime)]
         (when @running?
           (Thread/sleep 50)
           (let [{:keys [s]} @chat
                 now (when-let [{:keys [id what]} @turn] [id what (count (:messages @(:state s))) @(:signs s)])
                 late? (and now (= now before) (< (* 1000000 bound-ms) (- (System/nanoTime) since)))]
             (when late? (swap! problems conj (str "A turn stood still: " (second now) " " ((:condition s)))))
             (recur now (if (or late? (not= now before)) (System/nanoTime) since)))))))
    #(reset! running? false)))

(defn- complete-rounds? [messages]
  (let [answered (into #{} (keep :tool_call_id) messages)]
    (every? answered (mapcat #(map :id (:tool_calls %)) messages))))

(defn- alive [seconds]
  (filter #(str/includes? (.orElse (.commandLine (.info ^ProcessHandle %)) "") (str "sleep " seconds))
          (iterator-seq (.iterator (ProcessHandle/allProcesses)))))

(defn- holders
  "The process and those that it hangs on, with the time since each started."
  [^ProcessHandle command]
  (str/join "\n  below " (for [^ProcessHandle p (take 8 (take-while some? (iterate #(.orElse (.parent ^ProcessHandle %) nil) command)))
                               :let [line (.orElse (.commandLine (.info p)) "?")
                                     since (some-> ^java.time.Instant (.orElse (.startInstant (.info p)) nil) (java.time.Duration/between (java.time.Instant/now)) .toSeconds)]]
                           (str (.pid p) ", " since " s: " (subs line 0 (min 160 (count line)))))))

(defn- play
  "What went wrong with the orders of one seed, or nil."
  [seed]
  (let [random (Random. seed)
        seconds (+ 600000 seed)
        root (.getCanonicalFile (.toFile (Files/createTempDirectory "faults" (make-array FileAttribute 0))))
        over (promise)
        calm? (atom false)
        codes (codes seconds)
        world {:chat (atom nil) :turn (atom nil) :shown (atom nil) :asking (ReentrantLock.) :problems (atom []) :notes (atom []) :log (atom [])}
        kinds (repeatedly 2000 #(pick random (into [:text :text :silent :signs-of-life :refuses :breaks-off :quick] (keys codes))))
        replies (map (fn [kind]
                       (fn [exchange]
                         (let [kind (if @calm? :text kind)]
                           (say! world "  model:" (name kind))
                           ((responder kind over codes) exchange))))
                     (doall kinds))
        actions (doall (repeatedly 14 #(vector (pick random [:prompt :prompt :prompt :stop :stop :answer :message :message :note :note :restart :pause])
                                               (.nextInt random 1200))))]
    (try
      (http/with-provider :openai-chat replies
        (fn [connection _]
          (let [world (assoc world :settings {:workspace (str (doto (io/file root "work") .mkdir)) :state-dir (io/file root "state") :model "m"
                                              :connection (assoc connection :retry-waits [0.05 0.2]) :context-windows {"m" 1000000}
                                              :interactive? true :background? true :save? true :global-resume? true :commands true})
                _ (open! world nil)
                unwatch! (watch! world)
                problem! #(swap! (:problems world) conj %)]
            (try
              (doseq [[action pause] actions] (act! world action random) (Thread/sleep (long pause)))
              ;; The service works again. The person is away and leaves questions open.
              (reset! calm? true)
              (say! world "calm")
              (let [{:keys [s post]} @(:chat world)
                    unread #(remove (comp tasks/ended :state) (tasks/all (:inbox @(:chat post))))]
                (when-not (within? #(empty? (unread))) (problem! (str "A message got no turn: " (mapv :state (unread)))))
                ;; Nobody reads the notes here, so each must still be there, and a digest must have named it.
                (let [inbox (:inbox @(:chat post)) notes @(:notes world)]
                  (when-not (within? #(empty? (tasks/untold inbox))) (problem! "A note was in no digest."))
                  (when-not (= notes (map :id (tasks/unread inbox))) (problem! (str "A note is lost: " (mapv (fn [id] [id (:at (tasks/task inbox id))]) notes) " but " (mapv (juxt :id :at :unread?) (tasks/unread inbox)))))
                  (when (and (seq notes) (not (within? (fn [] (str/includes? (pr-str (:messages @(:state s))) "from other agents: program program")))))
                    (problem! "The model has not heard of a note.")))
                (when-not (within? #(and (nil? @(:turn world)) (not (jobs/news? (:background s))))) (problem! "The end of a job was not told."))
                (when-not (complete-rounds? (:messages @(:state s))) (problem! "A call has no result.")))
              (finally
                (unwatch!)
                (deliver over true)
                (close! world)))
            (when-not (within? #(empty? (alive seconds))) (problem! (str "A command outlived the chat: " (str/join "\n" (map holders (alive seconds)))))))))
      (catch Throwable e (swap! (:problems world) conj (str "The test broke: " e)))
      (finally
        (deliver over true)
        (run! #(.destroyForcibly ^ProcessHandle %) (alive seconds))
        (run! #(io/delete-file % true) (reverse (file-seq root)))))
    (when-let [problems (seq (distinct @(:problems world)))]
      (str "FAULT_SEEDS=" seed "-" seed "\n" (str/join "\n" problems) "\nWhat happened:\n" (str/join "\n" @(:log world))))))

(defn- seeds []
  (if-let [[_ from to] (re-matches #"(\d+)-(\d+)" (or (System/getenv "FAULT_SEEDS") ""))]
    (range (parse-long from) (inc (parse-long to)))
    (range 1 13)))

(deftest a-chat-goes-on-whatever-hangs-floods-asks-or-breaks
  (with-redefs [provider/silence-limit-ms 700
                provider/ping-limit-ms 900
                session/question-ms 400
                jobs/stop-limit-ms 1000]
    (let [pool (Executors/newFixedThreadPool 4)]
      (try
        (doseq [failure (mapv deref (mapv #(.submit pool ^Callable (fn [] (play %))) (seeds)))]
          (is (nil? failure) failure))
        (finally (.shutdownNow pool))))))
