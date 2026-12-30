(ns parensail.agent.goal
  "A goal that a chat works on by itself, one turn after the other, until it is reached,
  blocked, at a limit or paused. The agent says that it is reached, and then the check
  decides. A restart keeps the goal."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [parensail.session.ledger :as ledger])
  (:import [java.util.concurrent CompletableFuture Executor TimeUnit]))

(def ^:private text-limit 4000)
(def ^:private default-turns 50)
(def ^:private idle-limit "Turns in a row without a cell. They only talk." 3)
(def ^:private retry-minutes "The waits after failed turns, for example without a network." [1 5 30])
(def ^:private patience-ms "How long background work keeps the next turn waiting." (* 30 60 1000))

(defn open
  "The goal of a chat from its ledger. event! gets {:type :goal} when a turn is due."
  [ledger event!]
  {:ledger ledger :event! event! :due? (atom false) :state (atom (get (ledger/entries ledger :goal) "now"))})

(defn- save! [{:keys [ledger state]} goal]
  (if goal (ledger/put! ledger :goal "now" goal) (ledger/remove! ledger :goal "now"))
  (reset! state goal))

(defn- change! [{:keys [state] :as goals} f & args] (save! goals (apply f @state args)))

(defn- note! [{:keys [event!]} & text] (event! {:type :notice :text (apply str text)}))

(defn active? [{:keys [state]}] (= :active (:status @state)))

(defn- now [] (System/currentTimeMillis))

(defn- duration [ms]
  (let [minutes (quot ms 60000)] (if (< minutes 60) (str minutes " min") (str (quot minutes 60) " h " (rem minutes 60) " min"))))

(defn- so-far [{:keys [turns limit started]}] (str "turn " turns " of " limit ", " (duration (- (now) started))))

(defn label "What the status line shows, or nil." [{:keys [state]}]
  (let [{:keys [status turns limit]} @state]
    (case status :active (str "goal " turns "/" limit) :paused "goal paused" nil)))

(defn describe [{:keys [state]}]
  (if-let [{:keys [text status check end said] :as goal} @state]
    (str "Goal, " (name status) ", " (so-far goal) "\n" text
         (when check (str "\nCheck: " check))
         (when end (str "\nUntil: " (java.util.Date. (long end))))
         (when said (str "\n" said)))
    "No goal. (goal \"text\") sets one, and the agent works on it until it is reached."))

;; What the person and the agent do

(defn announce!
  "Asks for the next turn, once."
  [{:keys [event! due?] :as goals}]
  (when (and (active? goals) (compare-and-set! due? false true)) (event! {:type :goal})))

(defn announce-again! "The interface that heard of the next turn is gone." [{:keys [due?] :as goals}]
  (reset! due? false)
  (announce! goals))

(defn start!
  "Sets the goal in place of an earlier one. :check is a shell line that must end with 0, or a
  form that must be true."
  [goals text {:keys [check turns hours]}]
  (when-not (and (string? text) (not (str/blank? text)) (<= (count text) text-limit))
    (throw (ex-info (str "Describe the goal in 1 to " text-limit " characters. Longer plans fit in a file.") {:argument true})))
  (when-not (and (or (nil? check) (and (string? check) (not (str/blank? check)))) (or (nil? turns) (pos-int? turns)) (or (nil? hours) (and (number? hours) (pos? hours))))
    (throw (ex-info "Expected {:check \"shell line or form\" :turns number :hours number}." {:argument true})))
  (save! goals (cond-> {:text text :status :active :turns 0 :limit (or turns default-turns) :started (now) :idle 0 :failures 0}
                 check (assoc :check check)
                 hours (assoc :end (+ (now) (long (* 3600000 hours))))))
  (describe goals))

(defn pause! [goals reason]
  (when (active? goals)
    (change! goals assoc :status :paused :said reason)
    (note! goals (str/join " " (remove str/blank? ["Goal paused." reason "(goal :resume) goes on."])))))

(defn resume! [{:keys [state] :as goals}]
  (let [{:keys [status turns limit]} @state]
    (when (or (nil? status) (= :reached status)) (throw (ex-info "There is no goal to go on with." {})))
    (change! goals #(-> (assoc % :status :active :idle 0 :failures 0)
                        (dissoc :said :end)
                        ;; Who resumes at a limit wants more of the same.
                        (cond-> (<= limit turns) (assoc :limit (+ turns default-turns)))))
    (describe goals)))

(defn clear! [{:keys [state] :as goals}]
  (let [{:keys [text]} @state]
    (save! goals nil)
    (if text (str "Goal cleared: " text) "No goal was set.")))

(defn end!
  "The agent ends the goal as :reached, :blocked or :paused. A check still has to confirm the first."
  [goals outcome said]
  (when-not (active? goals) (throw (ex-info "No goal is active." {})))
  (when-not (and (#{:reached :blocked :paused} outcome) (string? said) (not (str/blank? said)))
    (throw (ex-info "Expected :reached with the proof, :blocked with what you need, or :paused with the reason." {:argument true})))
  (change! goals assoc :claim outcome :said said)
  {:goal outcome :next "End your turn now."})

;; Between two turns

(defn- check-code [check]
  (str "(let [r " (if (str/starts-with? (str/triml check) "(") check (str "(sh " (pr-str check) ")"))
       "] (if (and (map? r) (:exit r)) {:pass (zero? (:exit r)) :out (str (:out r) (:err r))} {:pass (boolean r) :out (pr-str r)}))"))

(defn- check!
  "Why the goal is not reached, or nil."
  [evaluate! check]
  (let [result (try (evaluate! (check-code check)) (catch clojure.lang.ExceptionInfo e {:content (ex-message e)}))
        {:keys [pass out]} (if (string? result) (edn/read-string {:default (fn [_ value] value)} result) {:out (:content result)})]
    (when-not pass (let [out (str out)] (subs out (max 0 (- (count out) 3000)))))))

(defn- finish! [goals status said]
  (change! goals #(-> (assoc % :status status :said said) (dissoc :claim)))
  (note! goals (case status :reached "Goal reached" :blocked "Goal blocked" :limit "Goal stopped at its limit")
         " after " (so-far @(:state goals)) ". " said (when-not (= :reached status) " (goal :resume) goes on.")))

(def ^:private opening "Goal of this chat, written by the app and not a new message of the user.")

(defn prompt? "Whether text is a prompt of this namespace, and no words of the person." [text] (str/starts-with? (str text) opening))

(defn- prompt [{:keys [text check] :as goal} failed running]
  (str opening " This is " (so-far goal) ".\n\n" text "\n\n"
       (when failed (str "You said that it is reached, but the check " check " does not agree:\n" failed "\n\n"))
       (when (pos? running) (str running " background jobs have not ended for a long time. See whether they still work.\n\n"))
       "Look at the current state, then take the next real step. Keep the goal as it is written, and do not stop at a report or a question that you can answer yourself."
       " When all of it is done and you have seen the proof, call (goal/end :reached \"proof\")"
       (when check (str ". Then the check runs: " check))
       ". Call (goal/end :blocked \"what you need\") only if the same thing has stopped you for three turns and only the user can remove it."
       " To wait for background work, end your turn: its end wakes you."))

(defn pursue!
  "Runs the next turn for the goal, if one is due. Returns whether it ran. prompt! runs a turn
  and returns whether the agent did anything. running counts the background work."
  [{:keys [state due?] :as goals} {:keys [evaluate! prompt! running event!]}]
  (reset! due? false)
  (when (active? goals)
    (let [{:keys [claim said check turns limit end waits]} @state
          failed (when (and check (= :reached claim))
                   (event! {:type :status :text "Checking the goal"})
                   (check! evaluate! check))
          running (running)]
      (cond
        (and (= :reached claim) (nil? failed)) (finish! goals :reached said)
        (= :blocked claim) (finish! goals :blocked said)
        (= :paused claim) (do (change! goals dissoc :claim) (pause! goals said))
        (or (<= limit turns) (and end (< end (now)))) (finish! goals :limit (str "The last word on it: " (or said "none.")))
        ;; The end of a job wakes the agent. A server that runs on must not stop the goal.
        (and (pos? running) (< (- (now) (or waits (now))) patience-ms))
        (when-not waits
          (change! goals assoc :waits (now))
          (.execute ^Executor (CompletableFuture/delayedExecutor (long patience-ms) TimeUnit/MILLISECONDS) #(announce! goals)))
        :else
        (do (when failed (note! goals "The check of the goal does not agree yet: " check))
            (change! goals #(-> (update % :turns inc) (dissoc :claim :waits)))
            (let [acted? (prompt! (prompt @state failed running))]
              (when (active? goals)
                (change! goals #(if (or acted? (:claim %)) (assoc % :idle 0) (update % :idle inc)))
                (when (<= idle-limit (:idle @state)) (pause! goals (str "The agent did nothing in " idle-limit " turns.")))))
            true)))))

(defn turn-ended!
  "A turn of the chat is over, for the goal or for anything else."
  [{:keys [state] :as goals} ^Throwable problem]
  (when (active? goals)
    (cond
      (nil? problem) (do (when (pos? (:failures @state)) (change! goals assoc :failures 0)) (announce! goals))
      (instance? InterruptedException problem) (pause! goals "You stopped the turn.")
      :else (if-let [minutes (get retry-minutes (:failures @state))]
              (do (change! goals update :failures inc)
                  (note! goals "The goal goes on in " minutes " min.")
                  (.execute ^Executor (CompletableFuture/delayedExecutor (long minutes) TimeUnit/MINUTES) #(announce! goals)))
              (pause! goals (str "The turn failed again: " (or (ex-message problem) (class problem))))))))

(defn operations [goals]
  {"goal/start"
   {:example "(goal/start \"All tests pass on the new parser\" {:check \"bin/test\" :turns 50 :hours 8})"
    :usage (str "(goal/start \"goal\" {:check \"shell line or form\" :turns n :hours n}) makes this chat go on by itself, turn after turn, until the goal is reached."
                " Only when the user asks for that. The check must pass at the end. All options can be left out.")
    :invoke (fn ([text] (start! goals text {})) ([text options] (start! goals text (update-keys options keyword))))}
   "goal/end"
   {:usage "(goal/end :reached \"proof\"), :blocked with what you need from the user, or :paused if the user asked for it"
    :invoke (fn [outcome said] (end! goals (keyword outcome) said))}})
