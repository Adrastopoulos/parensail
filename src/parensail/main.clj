(ns parensail.main
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.config :as config]
            [parensail.duration :as duration]
            [parensail.session.history :as history]
            [parensail.image :as image]
            [parensail.session.media :as media]
            [parensail.platform :as platform]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.provider :as provider]
            [parensail.provider.access :as access]
            [parensail.release :as release]
            [parensail.repl.host :as repl]
            [parensail.security.sandbox :as sandbox]
            [parensail.runtime :as runtime]
            [parensail.server :as server]
            [parensail.setup :as setup]
            [parensail.session.core :as session]
            [parensail.session.sessions :as sessions]
            [parensail.ui.glass :as glass]
            [parensail.ui.overview :as overview]
            [parensail.ui.terminal :as term]
            [parensail.workspace.directory :as workspace]
            [parensail.workspace.suggestions :as suggestions])
  (:import [org.jline.terminal TerminalBuilder]))

(def ^:private usage
  "Usage: parensail [options] [PROMPT]
       parensail --chat [options] PROMPT
       parensail --setup | --resume [ID] | --sessions | --status | --repl | --eval FORM | --acp

The first start asks for a model service. It offers a key from your environment and a
model server on this computer first. (setup) in a chat, or --setup without one, adds
another service, signs in again, changes the model or removes a service.

Interactive work runs in the workspace sandbox. Host operations require consent.
Piped text is one prompt and cannot answer a permission request.
In scripts only the final answer goes to stdout. --verbose sends cells and results to stderr.
For an exact calculation the agent can return a checked string directly. Your
cell and host permissions apply before it runs, as for any other action.

  -C, --workspace DIR   Work in DIR instead of the launch directory
  --setup               Choose or change your model services, also with a pipe
  --model ID            Select a model; --models lists available IDs
  --provider NAME       Select a configured endpoint
  --effort LEVEL        Set reasoning effort
  --chat                Open the chat in the terminal and send PROMPT as its first message.
                        With --resume ID it is the next message of that chat.
  --resume [ID]         Resume any ID here; no ID selects the latest local chat
  --sessions            List saved chats across directories
  --chats               Show all open chats on one screen, those that wait for you first.
                        Enter shows a question with its whole command and its folder. There y
                        allows it once and n refuses it. q leaves
  --status              Say for scripts what each open chat does, in one line of JSON each.
                        state is idle, works, asks (it waits for you), silent (it does not
                        answer) or unknown (an older release), and quietSeconds is the
                        time since its last sign of work. title, question and said name the
                        chat, what it asks you and how its last answer begins
  --no-history          Keep this conversation in memory only
  --persist TIME        Unattended sandbox work for at most TIME (e.g. 8h), with
                        persistent reasoning if the model has it
  --auto                No prompts. Run workspace cells; block ungranted host actions.
  --full                Run host commands and tools with your account. Personal policy
                        still applies; sign-ins and sensitive pushes need confirmation.
                        Keep it on with :full true in the settings file.
  --read PATH           Also mount a file or directory read-only (repeatable)
  --tool FILE           Add a trusted executable to the workspace PATH (repeatable)
  --read-only           Block writes and disable host operations
  --ask                 Confirm every model-generated cell
  --yes                 Run sandboxed cells in scripts without prompting
  --allow-command EDN   Preapprove one exact host/run argument vector (repeatable)
  --allow-search        Allow web searches for this invocation, not URL reads or other tools
  --clean               Ignore saved live changes and run the release as installed
  --inline              Keep interactive output in normal terminal scrollback
  --no-mouse            Leave wheel and drag to the terminal, for native selection. Keep it
                        with :mouse false in the settings file; --mouse overrides that.
  --trace MODE          Interactive cell detail: quiet, compact (default), full
  --image FILE          Attach a PNG, JPEG, GIF or WebP image to PROMPT (repeatable)
  --verbose             Full cells and results; scripts send them to stderr
  --repl                Open a sandboxed Clojure REPL without a model
  --eval FORM           Evaluate one cell and exit
  --acp                 Serve an Agent Client Protocol client over stdio
  --version             Show the version
  --config FILE         Read trusted EDN settings (default ~/.config/parensail/config.edn)

Starting in your home directory or above opens a private scratch folder instead.
Files there persist. (cd \"dir\") keeps the conversation and resets the worker and grants.
Explicit --resume ID and (resume \"id\") keep the current directory; use -C to choose it.
In a prompt, @src/file or @\"a file.txt\" attaches up to four exact workspace
files, each up to 4 KiB and 100 lines. Plain names do not attach. Snapshots stay
with saved chats. Hidden paths, links, likely credential files, binary data, --ask,
piped input and modified live code do not get automatic previews.
A line that starts with ( runs as Clojure in the REPL that the agent uses. The functions
that control Parensail are there too, and (help) lists them. Stopping keeps your definitions.
Use (new-chat) for an empty conversation. (history \"id\") reads a saved chat without switching.
Ask Parensail to change itself: its agent loop, commands and terminal are live code.
(live) shows the changes. (live :save) keeps them for later sessions, (live :undo) removes
the last one and (live :reset) returns to the release. (self/source name) shows any code.

Set PARENSAIL_BASE_URL (including API version path), PARENSAIL_MODEL and, if needed,
PARENSAIL_API_KEY and PARENSAIL_PROTOCOL (openai-chat, openai-responses or anthropic-messages).

Example config.edn:
{:provider :local :model \"model-id\"
 :providers {:local {:protocol :openai-chat :base-url \"http://localhost:8000/v1\"}}
 :web {:search false} :commands true :agents true}

A profile can set :api-key-env to the name of a credential variable, or :api-key-file
to a file beside config.edn that has only the key. Without either, no key is sent.
:sign-in :openrouter uses your account there in place of a key, and (setup) signs you in.
For another service with OAuth and PKCE, :sign-in is a map with :authorization-endpoint,
:token-endpoint, :scope and the :client-id that you registered there, and :port or
:redirect-uri if fixed. (login) and (logout \"name\") work for these services too.
Set :context-windows {\"model-id\" 128000} globally or per provider for models whose
catalog omits the window. The terminal shows reported input, not an estimate.
Set :prices {\"model-id\" {:input 3 :output 15 :cache-read 0.3}} in the same places, for a
million tokens in dollars, to see in (status) what a chat costs. :cache-write and
:cache-write-long (an hour) are optional too. A missing cache price counts as input.
Set :responses-url \"https://example.org/v1/alternate\" in the profile of a gateway that also serves
the Responses API. Parensail then reads the effort levels and context window of each model there,
and --persist and (persist \"8h\" \"goal\") use persistent reasoning for a model that has it.
:web {:search {:server :name :tool \"search\"}} enables direct reads by approval, and search
with this tool of a server in :mcp. The tool gets {:query text}, and with
:arguments {:max 8} beside :tool also these. Use :web {:search false} for reads only and
(open \"url\") to read a page without searching. :web true is the same, because a search
needs the name of its server. (web/search \"words\") sends your query;
(web :on) allows agent searches until reset. Never include confidential terms in queries.
Use :mcp {:name {:command \"...\" :args [...]}} for stdio or
:mcp {:name {:url \"https://example.org/mcp\" :token-env \"TOKEN\"}} for HTTP.
(login) lists sign-ins. (login \"name\") opens the browser and (logout \"name\") forgets
one. Sign-ins stay in private files, or in memory with --no-history. Servers without
automatic registration take :oauth {:client-id \"…\" :client-secret-env \"NAME\"
:scope \"a b\" :port 3000}, and :redirect-uri if fixed. For a server that wants a key,
:api-key-env names the variable with it, which goes into the header x-api-key. :headers
maps each HTTP header to a trusted shell command that prints its value, for example
{\"x-api-key\" \"cat ~/.config/parensail/search-key\"}. :enabled false skips a server.
:mcp-file names a trusted JSON file with mcpServers (absolute or ~/ path). It runs
stdio servers and !command headers on the host. Entries in :mcp take precedence.
(mcp/tools server) and (mcp/tools server name) share the catalog until reset,
reconnection or a server change. (mcp/tools server {:refresh true}) reloads it.
Alt+A on a discovery request allows listing that server, not calling its tools.
Add :trust true to a server, or :trust [\"tool\" ...], to run its tools without asking.
An approval can also cover a tool, a server or a command such as make install.
(permissions) lists them, and (permissions :keep) saves them for this project.
Commits, branches and pushes of new commits to a task branch need no approval.
:home-paths [\"~/.cache/tool\" ...] lists parts of your home that commands and Git
hooks in the sandbox may read. They find them at the same place in their own home.
Memory keeps facts about each project on this computer: (memory) shows them, and
:memory false turns it off. :hooks-file can add a store that a team shares.
:agents {:limit 8} sets how many agents can run at a time.
Open chats can message each other: (peer/list) and (peer/send \"id\" :act \"text\"), which starts a
turn there and gets an answer. With :know it is a note that waits for the next turn of the
other chat. (peer/attention) shows and sets what may wake a chat. The messages use the
Agent2Agent protocol 1.0 on this computer only. A message and its answer survive a crash or
restart of either chat, but leaving a chat ends its open messages. After 50 messages in a
row without a word of yours, the next one is refused. Another A2A program can send too: make
a private folder NAME in the peers folder beside the saved chats. Each chat that you open
then keeps a file there with its address and a token for NAME. :peers false turns it off.
(file/view) shows the workspace with bounded previews of small files, samples
of large files and up to four immediate subfolders. (file/view \"a\" \"b\") shows
only the named files or folders. (file/lines path start end) reads a range.
These reads happen only on request, inside the workspace sandbox.
(sh! command & args) returns stdout and stops the cell on failure. The worker
loads clojure.data.json as json. Use (json/read-str text) for JSON strings.
(file/edit {\"a\" [[\"old\" \"new\"]] \"b\" [[\"was\" \"now\"]]}) checks all matches before
writing. Files are replaced individually. A concurrent edit can stop a later write.
In the terminal, (job/start \"shell line\") runs in the background, in the sandbox
unless you add {:host true}.
The agent resumes on completion. (jobs) lists jobs, (jobs \"id\") shows output and
(stop-job \"id\") stops one. (stop), changing workspace and leaving the chat stop jobs.
:init-file names a sandboxed prelude next to config.edn. The first model request,
(tools) or evaluation loads it. Opening or resuming a session does not run it.
:executables lists additional absolute or ~/ tool paths. Only the named files are
readable, not siblings or private libraries. System commands take precedence.
On macOS, swift, swiftc and clang work in the sandbox. Swift code with macros needs
-disable-sandbox there, because sandboxes cannot nest. Packages can need host/run.
Global AGENTS.md and skills/NAME/SKILL.md live in :guidance-dir (defaults to the
Parensail configuration directory). By default ~/.agents/skills is also searched;
setting :guidance-dir explicitly replaces both user locations. Workspace guidance
lives in AGENTS.md and .agents/skills/NAME/SKILL.md. In a subdirectory of a
repository, AGENTS.md of the directories above also applies. Subdirectory guidance and
skill bodies load on demand. Only descriptions enter the initial skill catalog.
Project guidance and rules can link to a Markdown file of the same project.
Rules live in rules/NAME.md alongside skills. (rules) lists them. YAML front matter:
alwaysApply: true adds instructions, description lists a rule for (rule/load name),
and condition (a regular expression or list, personal files only) holds a matching
cell once, so the model reads the rule before acting.
:policy-file names trusted Clojure beside config.edn. Its last form returns a
function of {:command line :argv args :cwd dir}, {:write dir} or {:read path}.
Return a reason to refuse an action, or nil. This checks command helpers and
workspace grants, not arbitrary code. Full access is not a sandbox.
To judge a line by the programs that it runs, and not by its words, see examples/policy.clj.
:hooks-file names trusted Clojure beside config.edn that runs with your account. Its
last value is a map of functions, all optional. Each gets a map with :session,
:workspace, :saved? and :agent? (true for a helper agent), and functions: (note! text) is
for the model with its next result or prompt, (tell! text) also starts a turn, (notice!
text) shows you a line, (mcp \"server\" \"tool\" {...}) calls a tool of a server in :mcp.
 :before-call gets :function and :args of a call by the model. A cell is \"repl\" with its
  code, and a new helper is \"agent/spawn\". Return why it must not run and what to do
  instead, or nil. If this hook fails or takes 10 s, the call does not run.
 :on-message gets :role and :content of each prompt and answer. Nobody waits for it.
 :on-waiting is called once when the chat has waited a minute for you. It gets :reason,
  \"question\" (it needs your answer to go on), \"done\" or \"failed\", and :text with the
  question, the last answer or the error. It is not called while background work runs.
 :beside runs beside the chat from its start and is interrupted at its end. It can loop
  and sleep. It starts again after (reload) and in another directory.
 :functions {\"space/name\" {:usage \"(space/name x) …\" :invoke f}} are for the model and you.
  f gets the map and then the arguments.
 :memory {\"shared\" {...}} adds a store of facts beside the files on this computer, under
  any name. Its functions get the map and then: :find words and a limit, :list a limit,
  :save a fact, :correct an ID and a fact, :forget an ID. Only :find is required. A fact is
  {:id :text :sources}, and :save and :correct return the new ID if there is one. The store
  gets a fact only with (memory/save \"...\" {:scope \"shared\"}), and the words of each
  (memory/find \"words\"). With :with-prompts true it also gets each prompt, and up to 6
  matching facts come with it. A store has 10 s to answer, or 3 s before a prompt. With
  --no-history it gets nothing. See examples/shared-memory.clj.
(status) lists what is active. (reload) loads the file again. See examples/hooks.clj.
At 70% of the model's context window, the model writes a summary in the background.
It then replaces the older messages between two turns, or at 80% of the window. Your
own words and those of other agents stay beside it as quotes. After more than three
summaries within 20 minutes the chat warns you and goes on with quotes only. The window comes from :context-windows or the
endpoint. If neither tells it, the chat says so and assumes 128000 tokens until the
endpoint refuses a request as too long. An image counts as 6400 characters, and a
request has up to 100 images. The latest exchange always stays intact.
Use (context) to see what was replaced and (recall \"text\") to search the full conversation.
Code navigation uses installed language servers. Use (code/references path line \"name\"),
code/definition or code/implementations with 1-based lines. Add 2 for the second
occurrence. (code/symbols \"Order\" [path]), (code/outline path) and (code/problems path)
search declarations and diagnostics. A :note flags incomplete results. Page with {:from n}.
TypeScript, Python, Go and Clojure run offline. Kotlin and Rust ask to run on the host
because their builds need your account. Override commands or add a server with
:language-servers {:clojure {:command [\"/path/clojure-lsp\"] :extensions [\"clj\"]}}.
:command-timeout-seconds optionally bounds project/run and host/run commands.
Saved sessions include prompts and tool results in local plaintext. Use --no-history
for sensitive work. Resuming restores the conversation, not live variables or grants.")

(defn- parse [args]
  (loop [[arg value & more :as args] args, opts {}]
    (case arg
      nil opts
      ("--help" "-h") {:action :help}
      "--version" {:action :version}
      ("--models" "--repl" "--sessions" "--chats" "--status" "--acp" "--setup")
      (do (when (:action opts) (throw (ex-info "Select one mode." {})))
          (recur (next args) (assoc opts :action (keyword (subs arg 2)))))
      "--read-only" (recur (next args) (assoc opts :read-only? true))
      ("--chat" "--yes" "--ask" "--auto" "--full" "--verbose" "--no-history" "--allow-search" "--inline" "--mouse" "--clean")
      (recur (next args) (assoc opts (keyword (subs arg 2)) true))
      "--no-mouse" (recur (next args) (assoc opts :mouse false))
      "--resume" (if (or (nil? value) (= value "-C") (str/starts-with? value "--"))
                   (recur (next args) (assoc opts :resume :latest))
                   (recur more (assoc opts :resume value)))
      ("-C" "--workspace" "--config" "--provider" "--model" "--effort" "--eval" "--persist" "--read" "--tool" "--allow-command" "--trace" "--image")
      (do (when (or (str/blank? value) (= value "-C") (str/starts-with? value "--"))
            (throw (ex-info (str "Expected a value after " arg) {})))
          (recur more (case arg
                        ("--workspace" "-C") (assoc opts :directory value)
                        "--persist" (assoc opts :budget (duration/parse value))
                        "--allow-command" (update opts :allowed-commands (fnil conj []) (edn/read-string value))
                        "--image" (update opts :image-files (fnil conj []) value)
                        "--read" (update opts :read-paths (fnil conj []) value)
                        "--tool" (update opts :executables (fnil conj []) value)
                        (assoc opts (keyword (subs arg 2)) value))))
      (if (str/starts-with? arg "-")
        (throw (ex-info (str "Unknown option: " arg) {}))
        (assoc opts :prompt (str/join " " args))))))

(defn- approve-once [tty? action]
  (when tty?
    (binding [*out* *err*]
      (println (term/display (pr-str action)))
      (print "Allow once? [y/N] ") (flush))
    (= "y" (read-line))))

(defn- script [{:keys [eval prompt budget verbose tty? image-files] :as settings} render!]
  (let [images (mapv #(media/read-file (workspace/resolve-path (System/getProperty "parensail.workspace" ".") %)) image-files)
        events (fn [{:keys [type text code title]}]
                 (when (and render! (not= :delta type)) (render! nil))
                 (case type
                   ;; The same response can contain a progress sentence and a
                   ;; tool call. Stream on a terminal; scripts get the final message below.
                   :delta (when render! (render! text))
                   (:notice :retry) (term/message! nil text)
                   :cell (cond verbose (term/message! nil code)
                               (and render! title (not= "quiet" (:trace settings)))
                               (term/message! nil (str "  " title)))
                   :result (when verbose (term/message! nil text))
                   nil))
        live (when (:connection settings) (image/open settings))
        session (session/open-session
                 (assoc settings :image live :event! events :interactive? tty?
                        :approve (partial approve-once (and tty? (not budget)))
                        :yes (or (:yes settings) (and budget (not (:ask settings))))))]
    (try
      (session/warm! session)
      (cond
        eval (let [result (session/evaluate! session eval)]
               (when-not (string? result) (throw (ex-info (repl/text result) {})))
               (println (term/display result)))
        prompt (do (session/prompt! session
                                    (if (seq images)
                                      {:content prompt :images (mapv #(media/add! (:own (:images session)) %) images)}
                                      prompt)
                                    budget)
                   (when-not render!
                     (let [text (term/display (:content (peek (:messages @(:state session)))))]
                       (print text)
                       (when-not (str/ends-with? text "\n") (println))
                       (flush))))
        :else (doseq [line (take-while #(and % (not= "(exit)" (second (commands/parse %)))) (repeatedly read-line))
                      :when (not (str/blank? line))]
                (println (term/display (repl/text (session/evaluate! session line))))))
      (finally
        ((:close! session))
        (image/close! live)
        (when render! (render! nil))))))

(defn- terminal? []
  (boolean (some-> (System/console) .isTerminal)))

(defn- work [{:keys [action eval prompt chat resume no-history budget image-files first?] :as opts}]
  (when-not (or eval (#{:models :sessions} action)) (image/prepare!))
  (let [env #(System/getenv %)
        cwd (System/getProperty "parensail.workspace" ".")
        location (when-not (#{:help :models :acp} action) (workspace/start cwd (:directory opts)))
        config (config/settings (config/read-config (:config opts)) opts env)
        direct? (or eval (= action :repl))
        tty? (terminal?)
        interactive? (and tty? (or chat (not prompt)) (not eval))
        settings (assoc (merge {:memory true :mouse true} config opts location) :tty? tty? :global-resume? (not= action :acp)
                        :file-mentions? (and (not action) (boolean (or prompt tty?)))
                        :save? (and (not direct?) (not no-history) (or resume interactive? budget))
                        :configured-executables (:executables config)
                        :executables (into (or (:executables config) []) (:executables opts))
                        :allowed-commands (:allowed-commands opts))
        ;; A :prompt in the settings means one answer and no chat.
        settings (if chat (-> settings (dissoc :prompt) (assoc :message prompt)) settings)
        settings (if (:switched? opts) (workspace/drop-grants settings) settings)]
    (when (and (:allow-search opts) (not (map? (:search (:web settings)))))
      (throw (ex-info "Name a search server in the settings first. See :web in --help." {})))
    (when (and image-files interactive?)
      (throw (ex-info "Use --image with a prompt. In the terminal, paste or drag the image." {})))
    (when-not (contains? #{nil "quiet" "compact" "full"} (:trace settings))
      (throw (ex-info "Choose quiet, compact or full for --trace." {})))
    (if (= action :sessions)
      (println (term/display (sessions/listing (history/all-recent settings))))
      (let [connection (when-not direct? (access/connect (merge config location) env))
            settings (assoc settings :connection connection)]
        (cond
          (= action :models) (doseq [model (provider/models connection)] (println (term/display model)))
          (= action :acp) ((requiring-resolve 'parensail.protocol.acp/serve!)
                           (fn [options]
                             (let [live (image/open settings)
                                   options (merge settings {:interactive? true :save? (not no-history) :image live} options)
                                   session (try (session/open-session options)
                                                (catch Throwable e (image/close! live) (throw e)))]
                               (assoc session
                                      :prompt! (fn [& args]
                                                 (image/person-present! live)
                                                 (apply (:prompt! session) args))
                                      :close! #(try ((:close! session)) (finally (image/close! live))))))
                           :no-history no-history :fork? true
                           :list-sessions (fn [dir]
                                            (let [folder (if dir (sandbox/workspace dir)
                                                             (:workspace (workspace/start cwd (:directory opts))))]
                                              (map #(assoc % :cwd folder)
                                                   (history/recent (assoc settings :workspace folder))))))
          interactive? (let [outcome (server/run (cond-> settings
                                                   first? (assoc :welcome {:note setup/rights :starters (suggestions/for-folder (:workspace settings))})))]
                         (if (= :reload outcome) outcome (when outcome (println outcome))))
          (and tty? prompt) (with-open [tty (-> (TerminalBuilder/builder) (.system true) (.nativeSignals false) .build)]
                              (script settings (term/stdout-stream tty)))
          (or prompt direct?) (script settings nil)
          :else (let [text (slurp *in*)]
                  (when-not (str/blank? text) (script (assoc settings :prompt text) nil))))))))

(defn- choose-service!
  "Asks for a model service in this terminal. Returns what to tell the person."
  [opts]
  (platform/check!)
  (:text (setup/start! {:env #(System/getenv %) :file (config/settings-file (:config opts))
                        :settings (workspace/start (System/getProperty "parensail.workspace" ".") (:directory opts))
                        :forms? (terminal?)})))

(defn- run [{:keys [action eval prompt chat resume no-history ask yes auto full budget image-files] :as opts}]
  (when (or (> (count (filter some? [action eval prompt])) 1)
            (and image-files (or action eval))
            (and resume (or action eval no-history)) (and ask (or yes auto full budget))
            (and full (or auto (:read-only? opts)))
            (and (:allow-search opts) (:read-only? opts))
            (and (:inline opts) (:mouse opts))
            (and no-history (= action :sessions))
            (and chat (or budget image-files)))
    (throw (ex-info "Incompatible options. See parensail --help." {})))
  (when (and chat (not prompt))
    (throw (ex-info "Expected a prompt after --chat." {})))
  (when (and chat (not (terminal?)))
    (throw (ex-info "--chat needs a terminal. Without one, leave it out to get one answer." {})))
  (let [first? (and (terminal?) (not eval) (contains? #{nil :models} action) (setup/needed? (:config opts) #(System/getenv %)))]
    (if (= :setup action)
      (some->> (choose-service! opts) println)
      (do (when first? (println (choose-service! opts)))
          (work (cond-> opts (and first? (nil? action) (or chat (not prompt))) (assoc :first? true)))))))

(defn start
  "Runs the application with these arguments and returns the exit code."
  [& args]
  (try
    (let [opts (parse args)
          restart (System/getProperty "parensail.resume")]
      (release/remember!)
      (case (:action opts)
        :help (do (println usage) 0)
        :version (let [{:keys [version revision]} (runtime/info)]
                   (println (str "Parensail " (or version "from a checkout") (when revision (str " (" (subs revision 0 7) ")"))))
                   0)
        :chats (do (if (and (terminal?) (glass/able?))
                     (overview/show! {:conditions #(peers/conditions {}) :question #(peers/question {} %) :answer! #(peers/answer! {} %1 %2 %3)})
                     (println (term/display (overview/text (peers/conditions {})))))
                   0)
        :status (do (run! #(println (json/write-str % :escape-slash false)) (peers/conditions {})) 0)
        (if (= :reload (run (if (seq restart)
                              ;; The first message was sent before the restart.
                              (merge (dissoc opts :model :effort :prompt :chat) (select-keys (edn/read-string restart) [:resume :directory :switched? :provider :provider-changed?]))
                              opts)))
          75
          0)))
    (catch InterruptedException _
      (binding [*out* *err*] (println "Stopped."))
      130)
    (catch Exception e
      (binding [*out* *err*]
        (println "parensail:" (term/display (or (ex-message e) (.getSimpleName (class e))))))
      1)))

(defn -main [& args]
  (platform/leave-terminal!)
  (let [code (apply start args)]
    (flush)
    ;; Work that did not react to its stop must not keep the process.
    (System/exit code)))
