(ns parensail.options
  "The command line: one table of commands and one of options. The parser, every help
  text and every error come from them."
  (:require [clojure.string :as str]
            [clojure.tools.cli :as cli]
            [parensail.duration :as duration]))

(def commands
  "What parensail does, by its first word. Without one it opens a chat, or answers a prompt."
  [{:name "resume" :args "[ID] [PROMPT]" :text "Go on with a saved chat, the latest one here without ID"}
   {:name "chats" :text "Show all open chats on one screen, and answer their questions"}
   {:name "status" :text "Say for scripts what each open chat does, as JSON"}
   {:name "setup" :text "Add or change your model services"}
   {:name "models" :text "List the models of the service"}
   {:name "repl" :text "Open a Clojure REPL in the sandbox, without a model"}
   {:name "eval" :args "FORM" :text "Run one form in the sandbox, without a model"}
   {:name "acp" :text "Serve an editor with the Agent Client Protocol"}
   {:name "bridge" :text "Connect a desktop client to the chats on this computer"}
   {:name "help" :args "[TOPIC]" :text "Show a page of the manual, or list the pages"}])

(def ^:private talk "Where a model works." #{"" "resume" "acp"})
(def ^:private screen "Where the terminal shows a chat." #{"" "resume"})
(def ^:private sandbox "Where code runs in the sandbox." (into talk ["repl" "eval"]))

(defn- any-of [& values] [(set values) (str "Choose " (str/join ", " (butlast values)) " or " (last values) ".")])

(def table
  "Each option with its :spec for tools.cli, the commands that take it :in, the :group in
  which the help shows it, and whether the first screen has it too: :main?."
  (let [several [:multi true :update-fn (fnil conj [])]]
    [{:group "Chat" :in screen :main? true :spec [nil "--chat" "Open the chat with PROMPT as its first message"]}
     {:group "Chat" :in (conj sandbox "setup" "status" "chats") :main? true :spec ["-C" "--workspace DIR" "Work in DIR, not here. With chats or status, show only its chats" :id :directory]}
     {:group "Chat" :in screen :spec (into [nil "--image FILE" "Attach an image to PROMPT (repeatable)" :id :image-files] several)}
     {:group "Chat" :in screen :main? true :spec [nil "--persist TIME" "Work without you for at most TIME, such as 8h" :id :budget :parse-fn duration/parse]}
     {:group "Chat" :in #{"" "acp"} :main? true :spec [nil "--no-history" "Keep the chat in memory only"]}
     {:group "Model" :in talk :main? true :spec [nil "--model ID" "Choose a model"]}
     {:group "Model" :in (conj talk "models") :spec [nil "--provider NAME" "Choose a service of your settings"]}
     {:group "Model" :in talk :spec [nil "--effort LEVEL" "Set the reasoning effort"]}
     {:group "Permissions" :in sandbox :main? true :spec [nil "--read-only" "Write nothing, and run nothing outside the sandbox" :id :read-only?]}
     {:group "Permissions" :in sandbox :main? true :spec [nil "--ask" "Ask before each cell"]}
     {:group "Permissions" :in sandbox :main? true :spec [nil "--auto" "Never ask. What is not allowed does not run"]}
     {:group "Permissions" :in sandbox :main? true :spec [nil "--full" "Run commands and tools with the rights of your account"]}
     {:group "Permissions" :in sandbox :spec [nil "--yes" "Run cells of a script without asking"]}
     {:group "Permissions" :in sandbox :spec (into [nil "--read PATH" "Let the sandbox read a file or directory (repeatable)" :id :read-paths] several)}
     {:group "Permissions" :in sandbox :spec (into [nil "--tool FILE" "Add a trusted program to the sandbox (repeatable)" :id :executables] several)}
     {:group "Permissions" :in sandbox :spec (into [nil "--allow RULE" "Allow what a rule names, such as 'Bash(make install)' (repeatable)"] several)}
     {:group "Permissions" :in sandbox :spec (into [nil "--deny RULE" "Never run what a rule names (repeatable)"] several)}
     {:group "Display" :in screen :spec [nil "--inline" "Write to the normal scrollback of the terminal"]}
     {:group "Display" :in screen :spec [nil "--[no-]mouse" "Use the mouse for scrolling and selection, or leave it to the terminal"]}
     {:group "Display" :in screen :spec [nil "--trace MODE" "Show each cell quiet, compact or full" :validate (any-of "quiet" "compact" "full")]}
     {:group "Display" :in sandbox :spec [nil "--verbose" "Show cells and results, in scripts on the standard error"]}
     {:group "Display" :in #{"chats"} :spec [nil "--saved" "List saved chats. Without -C, include all directories"]}
     {:group "Display" :in #{"status"} :spec [nil "--brief" "Leave out all text of the chats, and their titles and directories"]}
     {:group "Program" :in (into sandbox ["setup" "models" "chats" "bridge"]) :spec [nil "--config FILE" "Read the settings from FILE"]}
     {:group "Program" :in talk :spec [nil "--clean" "Ignore saved live changes"]}
     {:group "Program" :in (into #{""} (map :name) commands) :main? true :spec ["-h" "--help" "Show the help, also of a command"]}
     {:group "Program" :in #{""} :main? true :spec [nil "--version" "Show the version"]}]))

(def ^:private conflicts
  "Options that contradict each other."
  [[:ask :yes] [:ask :auto] [:ask :full] [:ask :budget] [:full :auto] [:full :read-only?]
   [:inline :mouse] [:chat :budget] [:chat :image-files]])

(defn- fail! [text] (throw (ex-info text {})))

(defn- option-id [{[_ long & more] :spec}]
  (or (:id (apply hash-map (rest more))) (keyword (second (re-find #"^--(?:\[no-\])?([a-z-]+)" long)))))

(defn- option-name [id]
  (some #(when (= id (option-id %)) (str "--" (second (re-find #"^--(?:\[no-\])?([a-z-]+)" (second (:spec %)))))) table))

;; Help

(defn- columns [rows]
  (let [width (apply max (map (comp count first) rows))]
    (map (fn [[left right]] (str/trimr (format (str "  %-" width "s  %s") left right))) rows)))

(defn- option-row [{[short long text] :spec}]
  [(str (if short (str short ", ") "    ") long) text])

(defn- groups [options]
  (str/join "\n" (for [group (distinct (map :group options))]
                   (str group "\n" (str/join "\n" (columns (map option-row (filter #(= group (:group %)) options)))) "\n"))))

(defn- command-row [{:keys [name args text]}]
  [(str name (when args (str " " args))) text])

(defn help
  "The first screen, or the help of the command with this name."
  ([]
   (str "Usage: parensail [OPTIONS] [PROMPT]\n"
        "       parensail COMMAND [OPTIONS]\n\n"
        "Opens a chat in the current directory, or answers PROMPT and ends.\n\n"
        "Commands\n" (str/join "\n" (columns (map command-row commands)))
        "\n\nOptions\n" (str/join "\n" (columns (map option-row (filter :main? table))))
        "\n\n`parensail help` lists the pages of the manual, and `parensail help options` all options."))
  ([name]
   (let [{:keys [text args]} (some #(when (= name (:name %)) %) commands)]
     (str "Usage: parensail " name " [OPTIONS]" (when args (str " " args)) "\n\n" text ".\n\n"
          (str/trimr (groups (filter #(contains? (:in %) name) table)))))))

(defn page
  "All options, as a page of the manual."
  []
  (str "# Options\n\nAll options of the command line.\n\n```text\n" (str/trimr (groups table)) "\n```\n"))

;; Parsing

(defn- distance
  "How many letters to add, remove or replace to make b from a."
  [a b]
  (peek (reduce (fn [row [i x]]
                  (reduce (fn [next [j y]] (conj next (min (inc (peek next)) (inc (row (inc j))) (+ (row j) (if (= x y) 0 1)))))
                          [(inc i)] (map-indexed vector b)))
                (vec (range (inc (count b)))) (map-indexed vector a))))

(defn- nearest [option]
  (let [word (str/replace option #"^-+" "")
        names (concat (map :name commands) (map #(subs (option-name (option-id %)) 2) table))
        ;; Of two names that are as near, the one that begins like the word.
        alike (fn [name] (count (take-while true? (map = word name))))
        [miss _ best] (first (sort (map #(vector (distance word %) (- (alike %)) %) names)))]
    (when (<= miss (max 2 (quot (count word) 3)))
      (if (some #(= best (:name %)) commands) (str "the command parensail " best) (str "--" best)))))

(defn- explain [error]
  (if-let [option (second (re-matches #"Unknown option: \"(.*)\"" error))]
    (str "There is no option " option "."
         (if-let [near (nearest option)] (str " Do you mean " near "?") " `parensail help options` lists all."))
    (str error (when-not (str/ends-with? error ".") "."))))

(defn- options-of [args]
  (let [{:keys [options arguments errors]} (cli/parse-opts args (map :spec table) :subcommand true :strict true :no-defaults true)]
    (when (seq errors) (fail! (explain (first errors))))
    (when-let [id (some (fn [[id value]] (when (and (string? value) (str/blank? value)) id)) options)]
      (fail! (str (option-name id) " needs a value.")))
    [options arguments]))

(defn known
  "The options of a command line that an earlier release has accepted. What this release
  does not know any more is left out."
  [args]
  (:options (cli/parse-opts args (map :spec table) :strict true :no-defaults true)))

(defn- together [& maps]
  (apply merge-with (fn [a b] (if (vector? a) (into a b) b)) maps))

(defn- check! [name options]
  (doseq [id (keys options)]
    (when-not (some #(and (= id (option-id %)) (contains? (:in %) name)) table)
      (fail! (if (= "" name)
               (str (option-name id) " needs a command. See `parensail help options`.")
               (str (option-name id) " does not go with " name ". See `parensail " name " --help`.")))))
  (doseq [[a b] conflicts]
    (when (and (get options a) (get options b)) (fail! (str (option-name a) " and " (option-name b) " contradict each other.")))))

(defn- words [arguments] (when (seq arguments) (str/join " " arguments)))

(defn parse
  "The options of a command line as a map, with the name of its :command, which is \"\"
  for a chat or a prompt. Options can stand before and after a command."
  [args]
  (let [[before [name & more :as arguments]] (options-of args)
        command (some #(when (= name (:name %)) %) commands)]
    (if-not command
      (do (check! "" before)
          (cond-> (assoc before :command "") name (assoc :prompt (words arguments))))
      (let [[after arguments] (options-of more)
            [argument & left] (when (:args command) arguments)
            [last-options left] (if (and argument (= "resume" name)) (options-of left) [nil (if (:args command) left arguments)])
            options (assoc (together before after last-options) :command name)]
        (check! name (dissoc options :command))
        (when (and (seq left) (not= "resume" name))
          (fail! (str "parensail " name " takes no " (pr-str (words left)) ". To send words that begin with " name " as a prompt, put all of them in quotes.")))
        (case name
          "resume" (cond-> (assoc options :resume (or argument :latest)) (seq left) (assoc :prompt (words left)))
          "eval" (if (or argument (:help options)) (assoc options :eval argument) (fail! "parensail eval needs a form, such as '(+ 40 2)'."))
          "help" (assoc options :topic argument)
          options)))))
