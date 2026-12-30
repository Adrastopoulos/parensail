(ns parensail.agent.loop
  "The agent loop. It runs in the live image, so a running session can replace
  any function here. Each round calls `step` again, and so uses its new
  definition. The caller supplies every effect: :complete, :evaluate,
  :checkpoint!, :on-request and :steer!, and :compact, which tells what part of a
  long chat the next request sends. A prompt, a correction
  and the value of a cell are text or, with images, a map of :content and :images."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.agent.context :as context]
            [parensail.platform :as platform])
  (:import [java.util Collection]
           [java.util.concurrent ExecutionException Executors Future]))

(def instructions (slurp (io/resource "parensail/system.md")))

(defn initial-history [{:keys [workspace model git? operations read-only? helpers read-paths
                               guidance unattended? executables session-id history? live-note mode scratch-origin shared?]}]
  [{:role "system"
    ;; Directory and session ID differ between chats. Keep them after stable
    ;; instructions, so providers can reuse the common prefix across sessions.
    ;; What changes from turn to turn belongs to `run`, not here.
    :content (str instructions
                  "\nModel: " (pr-str model)
                  "\nSandbox: " (if read-only? "read-only" "writable only in the workspace and in $TMPDIR, not in /tmp. Git config and hooks are protected")
                  (when (and git? (not read-only?))
                    ". Git works in it, also signed commits: (sh \"git\" \"commit\" \"-m\" \"Title\\n\\nReason\") needs no file and no shell")
                  ". Code and sh have no network"
                  (when-not (platform/own-ports?)
                    ", and what opens a port there, such as a test with a server, fails with \"Operation not permitted\"")
                  (when-let [web (seq (keep (fn [[name use]] (when (contains? operations name) use))
                                            [["web/read" "(web/read url) returns response headers and raw HTML"]
                                             ["web/page" "(web/page url) readable text"]
                                             ["web/search" "(web/search \"words\") finds sources"]]))]
                    (str ", but " (str/join ", " web)))
                  (when (contains? operations "host/run")
                    (str "\nOutside the sandbox: (host/run \"shell line\") also starts in the working directory, and has the network and all files and programs of the user. "
                         "sh lacks some of these programs, so one that it does not find can still be there. "
                         (cond (= mode :full) "It runs without a question."
                               unattended? "Nobody can answer now, so only commands that a rule allows run."
                               :else "The user confirms each line, so put the whole job in one, with the check of its result.")
                         " When a task needs this, start with it. A try in the sandbox first cannot work."))
                  (when (contains? operations "memory/save")
                    "\nWith memory/save, keep facts for later sessions: the user's standing preferences, decisions, and what took effort to find. Name their sources.")
                  (when-let [servers (get-in operations ["mcp/servers" :usage])]
                    (str "\n" servers ". (mcp/tools server) lists tools, (mcp/tools server tool) gives the schema. (mcp/call server tool args) takes a map."))
                  (when (and (not unattended?) (contains? operations "job/start"))
                    (str "\nNothing has to finish before you go on: a cell that takes longer than its wait keeps running, and the end wakes you if your turn is over."
                         " (job/start \"shell line\") starts a command that way at once"
                         (when (contains? operations "host/run") ", with {:host true} outside the sandbox")
                         ". Do other work, wait once with (job/wait id), or end the turn. Do not poll."))
                  (when (contains? operations "policy/check")
                    "\nPersonal command policy applies even in full access. Respect refusals.")
                  (when shared?
                    (str "\nThe user types Clojure in this same REPL, so definitions are shared both ways. Namespace app has the functions that control"
                         " Parensail, such as (app/models) and (app/status), also under their bare names. Use them only when the user asks. The user types them as commands, such as /status."))
                  (when (seq helpers) (str "\nUser definitions:\n" helpers))
                  guidance
                  (when-let [rules (get-in operations ["rule/load" :usage])] (str "\n" rules))
                  (when-let [skills (get-in operations ["skill/load" :usage])] (str "\n" skills))
                  "\nWorking directory: " (pr-str (str workspace)) " · " (System/getProperty "os.name")
                  (when (some? git?) (if git? " · Git checkout" " · no Git repository detected at launch"))
                  (when (contains? operations "host/run")
                    ;; The live image has a home of its own, too.
                    (str "\nHome of the user: " (pr-str (or (System/getProperty "parensail.home") (System/getProperty "user.home")))
                         ". In the sandbox, HOME and user.home are a temporary directory instead"))
                  (when scratch-origin
                    (str ", private scratch space where the user does not look. They started in " (pr-str (str scratch-origin))))
                  (when (seq executables) (str "\nExtra executables: " (pr-str (mapv #(.getName (io/file %)) executables))))
                  (when (seq read-paths) (str "\nRead-only mounts: " (pr-str read-paths)))
                  (when session-id (str "\nSession: " session-id (when-not history? " (not saved)")))
                  (when live-note (str "\n" live-note)))}])

(defn tool
  "Assemble the actual callable names once per turn. Documentation stays
  available through the runtime instead of being repeated on every call."
  [functions]
  {:name "repl"
   :description (str "Evaluate Clojure in the session's persistent workspace JVM. Returns printed output and the last value."
                     (when (contains? functions "file/view")
                       (str "\n(file/view) inspects an unfamiliar workspace in one call: names, sizes, numbered source and data samples, including small subfolders."
                            " (file/view \"a\" \"b\") for specific files. (file/lines path first last) for ranges."))
                     (when (contains? functions "sh!")
                       (str "\n(sh! \"shell line\") returns stdout or throws on failure. sh returns :exit :out :err. Paths are relative to the working directory."
                            " json/read-str uses string keys by default. (sh! \"python3\" \"-c\" script) runs Python with its standard library."))
                     (when (contains? functions "file/edit")
                       "\nUse (file/edit path old new) for one exact replacement or (file/edit {path [[old new] ...] ...}) for related edits. Previews are automatic. Only use file/write for a file you intend to create or fully replace.")
                     (when (contains? functions "session/name")
                       "\nIn your first cell, also name the chat after its task with (session/name \"2-5 words\"). Name it again when the task changes.")
                     (when (seq functions) (str "\nBindings: " (str/join " " (keys functions))))
                     (when (contains? functions "self/doc") "\nFunction help: (self/doc name)."))
   :parameters {:type "object" :required ["title" "code" "final" "reads" "wait"] :additionalProperties false
                :properties {:title {:type "string" :description "Visible action label, 2–5 words. E.g. Run pricing tests. No reasoning."}
                             :final {:type "boolean" :description (str "True for an exact, checked result. Return the answer string, print nothing, throw on failure. "
                                                                       "False to inspect the result before answering.")}
                             :reads {:type "boolean" :description "True if the cell only reads. Such cells of one answer run at the same time."}
                             :wait {:type ["integer" "null"]
                                    :description "Milliseconds to wait for the result, 250 to 600000. Null means 10000. After that the cell goes on in the background and its end is told to you. Each request reads the whole chat again, so wait once and long, not often."}
                             :code {:type "string"}}}})

(defn- computed-answer [{:keys [content images context]}]
  ;; A string value is printed with quotes. Require exactly that one value:
  ;; diagnostic output, truncation, held cells and exceptions need another look.
  ;; Do not use the Clojure reader on untrusted worker text.
  (when (and (not images) (not context) (str/starts-with? content "\""))
    (let [value (try (json/read-str content :extra-data-fn json/on-extra-throw) (catch Exception _ nil))]
      (when (and (string? value) (not (str/blank? value))) value))))

(defn tool-result [evaluate {:keys [id function]}]
  (let [{:keys [name arguments]} function
        {:strs [code title final wait]} (when (= name "repl")
                                          (try (json/read-str (str/trim arguments) :extra-data-fn json/on-extra-throw)
                                               (catch Exception _ nil)))
        result {:role "tool" :tool_call_id id}]
    (if (or (not (string? code)) (str/blank? code))
      (assoc result :content "Invalid tool call. Use repl with a non-empty code string.")
      (try
        (let [{:keys [failed] :as message}
              (merge result {:failed false}
                     (attachment/content (evaluate code (when (and (string? title) (not (str/blank? title))) title) (when (int? wait) wait))))]
          (cond
            ;; It goes on in the background.
            (nil? failed) (dissoc message :failed)
            (and (true? final) (computed-answer message)) (with-meta message {::answer (computed-answer message)})
            :else message))
        (catch clojure.lang.ExceptionInfo e
          (if (:redirected (ex-data e))
            (assoc result :skipped? true :content (ex-message e))
            (throw e)))))))

(defn- skip-calls [completed calls reason]
  (into completed (map (fn [{:keys [id]}] {:role "tool" :tool_call_id id :content reason :skipped? true})) calls))

(defn- reads? [{:keys [function]}]
  (try (true? (get (json/read-str (:arguments function)) "reads")) (catch Exception _ false)))

(defn- together
  "The calls that can run now: one, or several in a row that only read."
  [calls]
  (or (seq (take-while reads? calls)) (take 1 calls)))

(defn- results
  "Evaluates calls at the same time. A stop ends all of them."
  [evaluate calls]
  (if-not (next calls)
    [(tool-result evaluate (first calls))]
    (with-open [threads (Executors/newVirtualThreadPerTaskExecutor)]
      (try (mapv #(.get ^Future %) (.invokeAll threads ^Collection (mapv (fn [call] (bound-fn [] (tool-result evaluate call))) calls)))
           (catch ExecutionException e (throw (ex-cause e)))))))

(defn tools [{:keys [evaluate checkpoint! steer!]} messages calls]
  ;; A new instruction can supersede an in-flight plan. Acknowledge all tool IDs
  ;; without executing superseded actions or leaving half a round on disk.
  (loop [completed messages, pending calls]
    ;; A stop between two calls must not erase the result just returned.
    ;; The unstarted suffix still needs one acknowledgement per tool ID.
    (when (Thread/interrupted)
      (when checkpoint! (checkpoint! (skip-calls completed pending "Not run. Work stopped.")))
      (throw (InterruptedException.)))
    (if-let [input (when steer! (steer!))]
      (conj (skip-calls completed pending "Not run. The user redirected this task.")
            (merge {:role "user"} (attachment/content input)))
      (if (empty? pending)
        completed
        (let [now (together pending)
              more (drop (count now) pending)]
          ;; Publish the last success before starting another write. Only these
          ;; calls can be in flight if the process dies here.
          (when checkpoint!
            (checkpoint! (-> completed
                             (skip-calls now "Interrupted. Inspect the workspace before retrying; effects may be partial.")
                             (skip-calls more "Not run. Previous call interrupted."))))
          (when (Thread/interrupted) (throw (InterruptedException.)))
          (recur (into completed (results evaluate now)) more))))))

(defn- send!
  "Sends the next request, with one more message behind the transcript if there is an
  extra one. Returns the state with the :reply."
  [{:keys [complete compact on-request functions operations] now :facts} {:keys [messages cut start] :as state} extra]
  (let [base (when compact (compact))
        ;; A cut changes the start of the request anyway, so it can take the current facts.
        renew? (and now (not= cut (:cut base)))
        start (if renew? now start)
        messages (if renew? (assoc messages 0 {:role "system" :content (:system now)}) messages)]
    (when on-request (on-request {:start start :told now}))
    (assoc state :messages messages :cut (:cut base) :start start
           :reply (complete (cond-> (tool (or functions operations)) start (assoc :description (:description start)))
                            (cond-> (context/view messages base) extra (conj extra))))))

(defn- hand-in
  "The last request of a caller with a request limit. The model reports what it
  has, because an error here would lose all of it."
  [{:keys [turn-limit] :as session} state]
  (let [ask {:role "user" :content (str "You have used all " turn-limit " requests of this task. Call no tool. Report now what you found"
                                        " or did, how you checked it, and what is still open.")}
        {:keys [messages] {:keys [tool_calls content] :as reply} :reply} (send! session state ask)]
    (assoc state :done? true
           :messages (conj messages ask (if (seq tool_calls)
                                          {:role "assistant" :content (if (str/blank? content) "The request limit was reached before a report." content)}
                                          reply)))))

(defn- after-cut
  "The state after the person ended a reply to send a message. What the model had
  written stays, because the message can be about it."
  [{:keys [steer! checkpoint!]} {:keys [messages] :as state} partial]
  (if-let [input (when steer! (steer!))]
    (let [round (cond-> messages
                  (not (str/blank? partial)) (conj {:role "assistant" :content partial})
                  true (conj (merge {:role "user"} (attachment/content input))))]
      (when checkpoint! (checkpoint! round))
      (assoc state :messages round))
    ;; The person took the message back. Ask again.
    state))

(defn- answered
  "The state with the :reply of the model, or with the text that it wrote before the
  person :cut-off it."
  [session state]
  (try (send! session state nil)
       (catch clojure.lang.ExceptionInfo e
         (if (:redirected (ex-data e)) (assoc state :cut-off (str (:partial (ex-data e)))) (throw e)))))

(defn step
  "One round: a model reply, then its tool calls. Returns the next state. It has
  :done? when the reply made no call and so ends the turn."
  [{:keys [checkpoint!] :as session} state]
  (when (Thread/interrupted) (throw (InterruptedException.)))
  (let [{:keys [messages requests cut-off] {:keys [tool_calls] :as reply} :reply :as state} (answered session state)
        replied (conj messages reply)]
    (cond
      cut-off (after-cut session (dissoc state :cut-off) cut-off)
      (empty? tool_calls) (assoc state :messages replied :done? true)
      :else
      (let [round (tools session replied tool_calls)]
        (when checkpoint! (checkpoint! round))
        ;; `tools` appends a user correction instead of leaving the last tool
        ;; at the tail when steering won. Never finish over that correction.
        (if-let [answer (and (not (next tool_calls)) (str/blank? (:content reply)) (::answer (meta (peek round))))]
          (assoc state :messages (conj round {:role "assistant" :content answer ::computed true}) :done? true)
          (assoc state :messages round :requests (inc requests)))))))

(defn turn
  "Runs rounds until the model answers, or until :stop? tells after a round that
  the turn has to wait for someone. An agent that asked a question does."
  [{:keys [stop? turn-limit context start] :as session} history prompt]
  (loop [state {:messages (conj history (merge {:role "user"} (attachment/content prompt)))
                :requests 0 :start start :cut (:cut context)}]
    (cond
      (or (:done? state) (and stop? (stop?))) (:messages state)
      (and turn-limit (>= (:requests state) turn-limit)) (recur (hand-in session state))
      :else (recur (step session state)))))

(defn- changes
  "What the model must know if the facts at the start of a chat are not all true now.
  The start stays as it is, because a change there costs the whole prompt cache."
  [before now]
  (when (not= before now)
    (let [lines (fn [{:keys [system description]}] (str/split-lines (str system "\n" description)))
          without (fn [lines others] (str/join "\n" (remove (set others) lines)))
          [old new] [(lines before) (lines now)]]
      (str "The facts at the start of this conversation changed. Valid now:\n" (without new old)
           "\nNo longer valid:\n" (without old new)))))

(def ^:private fresh-repl "Fresh REPL. Earlier bindings are gone; file changes remain.")

(defn- bindings-lost?
  "Whether a cell ran since the model last heard of a fresh REPL. Without one there is
  nothing to lose, and a chat that is often resumed does not hear it each time."
  [messages]
  (boolean (first (keep (fn [{:keys [role context skipped?]}]
                          (cond (and (= "tool" role) (not skipped?)) true
                                (and context (str/includes? context fresh-repl)) false))
                        (rseq (vec messages))))))

(defn- with-notes [prompt notes]
  (if-let [notes (seq (remove nil? notes))]
    (let [{:keys [context] :as message} (attachment/content prompt)]
      (assoc message :context (str/join "\n\n" (cond-> (vec notes) context (conj context)))))
    prompt))

(defn run
  "One user turn after earlier messages. Returns the whole transcript, in which the
  first message is the system prompt. :context has the :start that the chat keeps and
  what the model was :told since."
  [{:keys [functions operations restarted? interrupted? context] :as session} messages prompt]
  (let [now {:system (:content (first (initial-history session)))
             :description (:description (tool (or functions operations)))}
        start (or (:start context) now)]
    (turn (assoc session :facts now :start start)
          (into [{:role "system" :content (:system start)}] messages)
          (with-notes prompt [(when (and restarted? (bindings-lost? messages)) (str fresh-repl " Look whether your files in $TMPDIR are still there."))
                              (when interrupted? "The previous task was interrupted. Its actions may have partially completed.")
                              (changes (or (:told context) start) now)]))))
