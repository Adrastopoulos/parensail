(ns parensail.security.permissions
  (:require [clojure.string :as str]))

;; A grant is a map of the parts of an action that must be equal. The person
;; sees which parts before they choose, so an action never widens a grant.
(def ^:dynamic *unattended* false)

(def ^:private open-ended
  "Programs that run whatever their arguments or the project's files say, so that
  no prefix limits them."
  #{"sh" "bash" "zsh" "fish" "dash" "env" "sudo" "su" "doas" "xargs" "find" "ssh" "nohup" "time" "exec" "eval" "osascript"
    "python" "python3" "node" "bun" "deno" "ruby" "perl" "php" "java" "clojure" "clj" "bb" "lua" "npx" "bunx" "uvx" "nix"
    "make" "just" "task" "npm" "pnpm" "yarn" "cargo" "go" "gradle" "mvn" "docker" "podman" "uv" "pip" "pip3" "poetry" "tox"
    "curl" "wget" "rm" "mv" "cp" "dd" "chmod" "chown" "kill" "launchctl" "security" "open"})

(def ^:private far-reaching
  "Subcommands that reach further than their name says, whatever the program is: they
  take any request or command, or change who may do what."
  #{"api" "auth" "login" "token" "secret" "secrets" "config" "configure" "alias" "extension" "plugin" "exec" "eval" "shell" "ssh"})

(defn command-prefix
  "The program with its subcommand that a person can allow with other options and
  values, such as [\"git\" \"commit\"]. Nobody knows here whether the second word of a
  program is a value or a part of the subcommand, so it counts when there is one.
  Nil when no prefix would be a limit."
  [[program & args]]
  (let [words (take 2 (take-while #(re-matches #"[a-z][a-z0-9-]*" %) args))]
    (when (and (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" program)
               (not (open-ended program))
               (seq words)
               (not-any? far-reaching words)
               ;; git/push asks about what matters in a push.
               (not (and (= "git" program) (#{"push" "remote" "submodule" "filter-branch"} (first words)))))
      (into [program] words))))

(defn- address [url]
  (second (re-find #"^(https?://[^/?#]+)" url)))

(defn scopes
  "What a person can allow besides this one action: :session, and maybe :wide.
  Each is a :grant and a :label."
  [{:keys [mcp tool outside-sandbox hook GET search cell operator? save-definitions widen control continue push login agent add-dir same-project?] :as action}]
  (cond
    (or cell operator? save-definitions widen control continue push login) nil
    mcp (let [server (name mcp)]
          (cond-> {:wide {:grant {:mcp mcp} :label (str "every tool of " server)}}
            tool (assoc :session {:grant {:mcp mcp :tool tool} :label (str server " " tool)})
            (= :list-tools (:request action)) (assoc :session {:grant action :label (str "list tools of " server)})))
    outside-sandbox (let [prefix (command-prefix outside-sandbox)]
                      (cond-> {:session {:grant action :label "this exact command"}}
                        prefix (assoc :wide {:grant {:prefix prefix} :label (str (str/join " " prefix) " …")})))
    hook {:session {:grant {:hook hook} :label (str "the " hook " hook of this project")}}
    agent {:wide {:grant {:agents true} :label "agents"}}
    (:peer action) {:session {:grant {:peer (:peer action)} :label "messages to this chat"}}
    search {:session {:grant action :label "this search"}
            :wide {:grant {:searches true} :label "web searches"}}
    add-dir (cond-> {:session {:grant action :label "this directory"}}
              same-project? (assoc :wide {:grant {:worktrees true} :label "worktrees of this repository"}))
    GET {:session {:grant action :label "this page"}
         :wide {:grant {:address (address GET)} :label (str "every page of " (address GET))}}
    :else {:session {:grant action :label "exactly this"}}))

(defn- covers?
  "Grants hold for one session's directory, which starts again with none when it moves."
  [{:keys [prefix] :as grant} {:keys [outside-sandbox GET] :as action}]
  (cond
    ;; Not only the same start: ["tool" "image"] does not allow "tool image delete".
    prefix (and outside-sandbox (= prefix (command-prefix outside-sandbox)))
    (:address grant) (and GET (= (:address grant) (address GET)))
    (:agents grant) (contains? action :agent)
    (:searches grant) (contains? action :search)
    (:worktrees grant) (and (contains? action :add-dir) (:same-project? action))
    (or (:mcp grant) (:hook grant) (:peer grant)) (= grant (select-keys action (keys grant)))
    :else (= grant action)))

(defn- trusted
  "Grants from the user's own configuration: :trust true, or the names of tools."
  [servers]
  (into #{} (mapcat (fn [[server {:keys [trust]}]]
                      (cond (true? trust) [{:mcp server}]
                            (nil? trust) nil
                            (and (vector? trust) (every? string? trust)) (map (fn [tool] {:mcp server :tool tool}) trust)
                            :else (throw (ex-info (str "Expected true or a vector of tool names for :trust of " (name server) ".") {})))))
        servers))

(defn policy [{:keys [read-only? ask auto full yes interactive? allowed-commands allow-search mcp kept-grants]}]
  (when-not (every? #(and (vector? %) (seq %) (every? string? %)) allowed-commands)
    (throw (ex-info "Each allowed command must be an exact argument vector." {})))
  (atom {:mode (cond read-only? :read-only
                     ask :ask
                     auto :auto
                     full :full
                     (or interactive? yes) :workspace
                     :else :ask)
         :grants (if read-only? #{} (into (trusted mcp) kept-grants))
         :search (if (and allow-search (not read-only?)) :on :ask)
         :commands (set allowed-commands)}))

(defn typed-url?
  "Whether url is in what the person wrote, or is the start of such a URL. An
  agent can only leave parts out, so this cannot carry anything to the server."
  [texts url]
  (let [typed (mapcat #(re-seq #"https?://[^\s<>\"'`\\]+" %) (filter string? texts))]
    (boolean (some (fn [^String full]
                     (let [full (str/replace full #"[.,:;!?)\]}]+$" "")]
                       (and (str/starts-with? full url)
                            (or (= full url) (str/ends-with? url "/")
                                (contains? #{\? \# \; \/ \&} (.charAt full (count url)))))))
                   typed))))

(defn change! [policy mode]
  (when-not (#{:ask :workspace :auto :full :reset} mode)
    (throw (ex-info "Use (permissions :workspace), :full, :auto, :ask or :reset." {})))
  (when (and (= :read-only (:mode @policy)) (not= mode :reset))
    (throw (ex-info "This is a read-only session." {})))
  (swap! policy
         (fn [current]
           (cond-> current
             (#{:reset :ask} mode) (assoc :grants #{} :commands #{}
                                          :search (if (= :off (:search current)) :off :ask))
             (not= mode :reset) (assoc :mode mode)
             (= [:reset :full] [mode (:mode current)]) (assoc :mode :workspace)))))

(defn search! [policy scope]
  (when (= :read-only (:mode @policy)) (throw (ex-info "This is a read-only session." {})))
  (when-not (#{:ask :on :off} scope) (throw (ex-info "Use (web :on), (web :ask) or (web :off)." {})))
  (swap! policy #(-> % (assoc :search scope) (update :grants (fn [grants] (into #{} (remove :search) grants))))))

(defn unattended? [policy]
  (or (= :auto (:mode @policy)) *unattended*))

(defn authorize! [policy approve action]
  (let [{:keys [mode grants commands search]} @policy]
    (cond
      (:cell action) (or (not= mode :ask) (true? (approve action)))
      (= mode :read-only) false
      ;; The core decided that this push only adds commits to a task branch.
      (and (:push action) (:routine? action) (not= mode :ask)) true
      (and (:search action) (= :off search)) (throw (ex-info "Web search is disabled for this session." {}))
      (and (:search action) (= :on search)) true
      ;; Only the person selects this mode. A push that can remove or publish the
      ;; work of others still needs an answer. A sign-in needs the person anyway.
      (and (= mode :full) (not (:push action)) (not (:login action))) true
      (some #(covers? % action) grants) true
      (and (:outside-sandbox action) (contains? commands (:outside-sandbox action))) true
      ;; This is a tool error, not a user refusal: a background task can still
      ;; finish unrelated work and report what it couldn't do.
      (unattended? policy)
      (throw (ex-info "Not run: no grant for this host action in unattended mode. Continue other work and report the limitation." {}))
      :else (let [answer (approve action)]
              (if-let [{:keys [grant]} (when (keyword? answer) (get (scopes action) answer))]
                (do (swap! policy update :grants conj grant) true)
                (true? answer))))))
