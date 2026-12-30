(ns parensail.workspace.git
  "Git for a session. Commits run in the sandbox, so hooks and filters cannot
  reach the host. The core adds only what the sandbox must not hold: signatures
  from the user's key, and pushes with the user's credentials."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform :as platform]
            [parensail.workspace.host :as host]
            [parensail.workspace.process :as process])
  (:import [java.io BufferedInputStream ByteArrayOutputStream EOFException File InputStream IOException RandomAccessFile]
           [java.nio.channels Channels]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files StandardCopyOption]
           [java.security MessageDigest]
           [java.util Base64 HexFormat]))

;; Git on the host

(def ^:private safe
  ;; Hooks and submodule settings can name files that the agent wrote.
  ["-c" "core.hooksPath=/dev/null" "-c" "core.fsmonitor=false" "-c" "safe.bareRepository=explicit"
   "-c" "push.recurseSubmodules=no" "-c" "fetch.recurseSubmodules=false"])

(def ^:private quiet-ssh
  "SSH must fail instead of asking for a passphrase on the terminal that we draw on."
  {"SSH_ASKPASS" "/usr/bin/false" "SSH_ASKPASS_REQUIRE" "force"})

(defonce ^:private found (atom nil))

(defn- installed?
  "Whether the person has Git. A session works without it."
  []
  (or @found
      (reset! found (some (fn [dir] (let [file (io/file dir "git")]
                                      (and (.canExecute file) (.isFile file) (not (platform/placeholder? file)))))
                          (str/split (or (System/getenv "PATH") "") #":")))))

(defn- execute [workspace argv]
  (when-not (installed?) (throw (ex-info "Git is not installed on this computer. Install it, then try again." {})))
  (let [builder (host/command workspace argv)]
    (doto (.environment builder)
      (.put "GIT_TERMINAL_PROMPT" "0")
      (.put "GIT_OPTIONAL_LOCKS" "0")
      (.putAll quiet-ssh))
    (host/execute builder {:read-stdout slurp} 120)))

(defn- git [workspace & args]
  (execute workspace (vec (concat ["git" "--no-pager"] safe args))))

(defn- output [workspace & args]
  (when (installed?)
    (let [{:keys [exit stdout]} (apply git workspace args)]
      (when (zero? exit) (not-empty (str/trim-newline (or stdout "")))))))

(defn- setting [workspace name] (output workspace "config" "--get" name))
(defn- enabled? [workspace name] (= "true" (output workspace "config" "--type=bool" "--get" name)))

(defn- identity-settings [workspace]
  ;; Ask only for the non-secret scalar settings we pass to sandboxed Git.
  ;; Git emits key LF value NUL in precedence order. Typed fields such as
  ;; paths and booleans still go through Git's own conversion separately.
  (let [text (output workspace "config" "-z" "--get-regexp" "^(user\\.(name|email)|core\\.(autocrlf|eol)|gpg\\.format)$")]
    (reduce (fn [settings record]
              (let [[k v] (str/split record #"\n" 2)]
                (assoc settings k (not-empty (str/trim-newline (or v ""))))))
            {} (when text (str/split text #"\u0000")))))

(def ^:private protected-config #"(?i)(?:.*/)?\.git/(?:modules/.*/|worktrees/[^/]*/)?config[^/]*")

(defn- included
  "The files that the configuration includes, also those that do not exist yet."
  [workspace]
  (for [[origin entry] (partition 2 (str/split (or (output workspace "config" "--show-origin" "-z" "--get-regexp"
                                                           "^include(if\\..*)?\\.path$") "")
                                               #"\u0000"))
        :let [from (io/file (str/replace-first origin #"^file:" ""))
              from (if (.isAbsolute from) from (io/file workspace (str from)))
              path (second (str/split entry #"\n" 2))]
        :when path]
    (cond (str/starts-with? path "~/") (io/file (System/getProperty "user.home") (subs path 2))
          (.isAbsolute (io/file path)) (io/file path)
          :else (io/file (.getParentFile (.getCanonicalFile from)) path))))

(defn- check-config!
  "Git runs commands that its configuration names. An include can make a file
  that the agent can write part of it, now or later."
  [workspace & [dirs]]
  (let [roots (map #(.toPath (.getCanonicalFile (io/file %))) (cons workspace dirs))]
    (doseq [^File file (included workspace)
            :let [path (.toPath (.getCanonicalFile file))]]
      (when (and (some #(.startsWith path ^java.nio.file.Path %) roots) (not (re-matches protected-config (str path))))
        (throw (ex-info (str "Git includes " (pr-str (str path)) " in its configuration, which the agent can change."
                             " Use host/run for this command.") {}))))))

;; Signatures

(def ^:private helper
  "#!/usr/bin/perl
# Git calls this as ssh-keygen. The core holds the key and signs only commits and tags.
use strict;
use Digest::SHA 'sha256_hex';
use Fcntl ':flock';
use MIME::Base64;

exec '/usr/bin/ssh-keygen', @ARGV unless $ARGV[1] eq 'sign';

sub contents { local $/; open(my $in, '<:raw', $_[0]) or return ''; scalar <$in> }

my ($directory) = $0 =~ m{(.*)/};
my $file = $ARGV[-1];
my $object = contents($file);
my $signature = \"$directory/\" . sha256_hex($object);
# The core reads objects of up to 1 MiB.
if (length($object) <= 1048576 && open(my $requests, '+<', \"$directory/requests\")) {
  # Commands that commit at the same time share the pipe.
  flock($requests, LOCK_EX);
  $requests->autoflush(1);
  print $requests encode_base64($object, ''), \"\\n\";
  close $requests;
  for (1 .. 3000) { last if -e $signature; select(undef, undef, undef, 0.02) }
}
if (-s $signature) {
  open(my $out, '>:raw', \"$file.sig\") or die;
  print $out contents($signature);
  exit 0;
}
unlink \"$file.sig\";
print STDERR \"Parensail could not sign this commit with your key.\\n\";
exit 1;
")

(defn- refusal [reason]
  (str "#!/bin/sh\necho '" reason " Commit with (host/run \"git\" \"commit\" ...).' >&2\nexit 1\n"))

(defn- signable?
  "A commit or tag object by this user, and nothing else that the key could sign."
  [^bytes data email]
  (let [text (String. data StandardCharsets/ISO_8859_1)
        person (str "[^\\n]*<" (java.util.regex.Pattern/quote (String. (.getBytes ^String email StandardCharsets/UTF_8)
                                                                       StandardCharsets/ISO_8859_1))
                    "> \\d+ [+-]\\d{4}\\n")]
    (boolean (or (re-find (re-pattern (str "\\Atree [0-9a-f]{40,64}\\n(?:parent [0-9a-f]{40,64}\\n)*author [^\\n]*\\ncommitter " person)) text)
                 (re-find (re-pattern (str "\\Aobject [0-9a-f]{40,64}\\ntype [a-z]+\\ntag [^\\n]+\\ntagger " person)) text)))))

(defn- signing-key
  "The user.signingkey of the configuration as it is now: a file, or the key itself."
  [workspace]
  (output workspace "config" "--type=path" "--get" "user.signingkey"))

(defn- sign
  "Reads the key and the program for each signature, because the user can change them
  while a chat is open. The configuration must still be out of the agent's reach."
  [{:keys [workspace scratch]} ^bytes data]
  (check-config! workspace)
  (when-let [key (signing-key workspace)]
    (let [literal (or (second (re-matches #"(?s)key::(.*)" key)) (re-matches #"(?s)(?:ssh|ecdsa|sk)-.*" key))
          program (or (output workspace "config" "--type=path" "--get" "gpg.ssh.program") "ssh-keygen")
          temporary #(File/createTempFile % nil (io/file scratch))
          key-file (when literal (doto ^File (temporary "key") (spit literal)))
          ^File file (temporary "object")
          signature (io/file (str file ".sig"))]
      (try
        (io/copy data file)
        (let [command (host/command workspace (cond-> [program "-Y" "sign" "-n" "git" "-f" (str (or key-file key))]
                                                literal (conj "-U")
                                                true (conj (str file))))
              _ (.putAll (.environment command) quiet-ssh)
              {:keys [exit]} (host/execute command nil 60)]
          (when (and (zero? exit) (.isFile signature)) (slurp signature)))
        (finally (.delete file) (.delete signature) (some-> ^File key-file .delete))))))

(def ^:private object-limit 1048576)

(defn- read-request
  "The next line, or \"\" for one that is too long. The sandbox can write anything."
  [^InputStream in]
  (let [line (ByteArrayOutputStream.)
        limit (* 2 object-limit)]
    (loop []
      (let [c (.read in)]
        (cond (= c 10) (if (< (.size line) limit) (.toString line StandardCharsets/US_ASCII) "")
              (neg? c) (throw (EOFException.))
              :else (do (when (< (.size line) limit) (.write line c)) (recur)))))))

(defn- answer!
  "Writes the signature where the helper looks for it, or an empty file. Only the
  core can write in dir."
  [dir signer line]
  (let [data (try (.decode (Base64/getDecoder) ^String line) (catch IllegalArgumentException _ nil))]
    (when (and data (<= 1 (alength ^bytes data) object-limit))
      (let [signature (when (signable? data (:email signer))
                        (try (sign signer data) (catch clojure.lang.ExceptionInfo _ nil)))
            name (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") data))
            part (File/createTempFile "answer" nil (io/file dir))]
        (spit part (or signature ""))
        (Files/move (.toPath part) (.toPath (io/file dir name))
                    (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))))))

(defn- serve!
  "Signs what comes through a named pipe in dir, so that the sandbox needs no
  socket. Returns the pipe and a function that ends this."
  [dir signer]
  (let [pipe (str dir "/requests")
        _ (when-not (zero? (:exit (host/execute (host/command dir ["/usr/bin/mkfifo" "-m" "600" pipe]) nil 10)))
            (throw (IOException. "Cannot create a named pipe.")))
        ;; With both ends open here, opening never waits and the pipe never ends.
        file (RandomAccessFile. pipe "rw")
        in (BufferedInputStream. (Channels/newInputStream (.getChannel file)))
        open? (atom true)]
    (doto (Thread. ^Runnable
           (fn []
             (try
               (while @open?
                 (let [line (read-request in)]
                   (when (seq line)
                     (Thread/startVirtualThread
                      #(try (answer! dir signer line) (catch IOException _ nil))))))
               (catch IOException _ nil)
               (finally (.close file))))
                   "commit-signatures")
      (.setDaemon true)
      .start)
    {:pipe pipe
     :close! (fn []
               ;; Closing a file does not wake a thread that reads it.
               (when (compare-and-set! open? true false)
                 (try (.write file 10) (catch IOException _ nil))))}))

(defn- script! [dir name text]
  (let [file (io/file dir name)]
    (spit file text)
    (.setExecutable file true)
    (str file)))

(defn- config-env
  "Settings for Git in the sandbox, which cannot read the user's own file."
  [settings]
  (into {"GIT_CONFIG_COUNT" (str (count settings))}
        (mapcat (fn [i [k v]] [[(str "GIT_CONFIG_KEY_" i) k] [(str "GIT_CONFIG_VALUE_" i) v]]) (range) settings)))

(defn- ignore-file [workspace]
  (let [file (io/file (or (output workspace "config" "--type=path" "--get" "core.excludesFile")
                          (str (System/getProperty "user.home") "/.config/git/ignore")))]
    (when (.isFile file) file)))

(defn- open-in [workspace dir private]
  (let [;; The core would run the program, and copy the file, that this names.
        trusted? (try (check-config! workspace) true (catch clojure.lang.ExceptionInfo _ false))
        values (identity-settings workspace)
        email (values "user.email")
        signed? (enabled? workspace "commit.gpgsign")
        format (or (values "gpg.format") "openpgp")
        reason (cond (not= "ssh" format) "This signature format is not available in the sandbox."
                     (not trusted?) "The sandbox does not sign, because the Git configuration includes a file that the agent can change."
                     (nil? email) "The sandbox does not sign, because Git has no user.email.")
        key (when (and signed? (nil? reason)) (signing-key workspace))
        reason (or reason (when-not key "The sandbox does not sign, because Git has no user.signingkey."))
        ignore (when trusted? (ignore-file workspace))
        settings (concat [["gc.auto" "0"] ["maintenance.auto" "false"]
                          ;; Git would record the tracked branch in its protected configuration.
                          ["branch.autoSetupMerge" "false"]
                          ["commit.gpgsign" (str signed?)]]
                         (keep (fn [name] (when-let [value (values name)] [name value]))
                               ["user.name" "user.email" "core.autocrlf" "core.eol"])
                         (when ignore
                           (io/copy ignore (io/file dir "ignore"))
                           [["core.excludesFile" (str dir "/ignore")]])
                         (when signed?
                           [["gpg.format" format] ["user.signingkey" "parensail"]
                            [(if (= "openpgp" format) "gpg.program" (str "gpg." format ".program"))
                             (script! dir "sign" (if reason (refusal reason) helper))]]))
        env (config-env settings)]
    ;; Last, because only :close! ends it.
    (merge {:env env} (when key (serve! dir {:workspace workspace :scratch private :email email})))))

(defn open
  "What a sandboxed command needs to commit as this user: :env, a directory to
  :read, and a :pipe to write to when commits are signed."
  [workspace]
  (let [dir (process/scratch!)
        private (process/scratch!)
        clean! (fn [] (process/clean! dir) (process/clean! private))]
    (try
      (let [{:keys [close!] :as opened} (open-in workspace dir private)]
        (assoc opened :read dir :close! (fn [] (when close! (close!)) (clean!))))
      (catch Throwable e (clean!) (throw e)))))

(defn location
  "Reuse the repository lookup for both project identity and initial context.
  The identity alone doesn't distinguish an ordinary folder from a repo root."
  [workspace]
  (let [dir (some-> (output workspace "rev-parse" "--path-format=absolute" "--git-common-dir") io/file .getCanonicalFile)]
    {:git? (some? dir)
     :project (cond (nil? dir) (str workspace)
                    (= ".git" (.getName dir)) (.getParent dir)
                    :else (str dir))}))

(defn project
  "The directory of the main checkout, also from its linked worktrees."
  [workspace]
  (:project (location workspace)))

(defn prefix
  "Where a workspace is in its checkout, for example \"docs/\". The top is \"\"."
  [workspace]
  (or (output workspace "rev-parse" "--show-prefix") ""))

;; Remotes

(defn- fail! [text] (throw (ex-info text {})))

(defn- lines [text] (if (str/blank? text) [] (str/split-lines text)))

(defn- remote! [workspace name]
  (let [remotes (lines (output workspace "remote"))
        name (or name (some #{"origin"} remotes) (when (= 1 (count remotes)) (first remotes)))]
    (when-not (some #{name} remotes) (fail! (str "No such remote. Remotes: " (str/join ", " remotes))))
    ;; Git also accepts old files for a remote that its configuration does not have.
    (when-not (setting workspace (str "remote." name ".url")) (fail! "This remote has no configured URL."))
    name))

(defn- contact
  "Runs Git with the network. SSH must not ask anything on the terminal."
  [workspace & args]
  (let [ssh (when-not (setting workspace "core.sshCommand") ["-c" "core.sshCommand=ssh -oBatchMode=yes"])
        {:keys [exit out stdout]} (apply git workspace (concat ssh args))]
    (when-not (zero? exit) (fail! (str "Git: " (str/trim (str out stdout)))))
    stdout))

(defn- remote-state
  "The remote's default branch and the commit of one branch, from the server. The
  local copy of these refs is writable in the sandbox."
  [workspace remote branch]
  (let [ref (str "refs/heads/" branch)]
    (reduce (fn [state line]
              (let [[value name] (str/split line #"\t")]
                (cond (and (= name "HEAD") (str/starts-with? value "ref: refs/heads/")) (assoc state :default (subs value 16))
                      (= name "HEAD") (assoc state :head value)
                      (= name ref) (assoc state :commit value)
                      :else state)))
            {} (lines (contact workspace "ls-remote" "--symref" remote "HEAD" ref)))))

(def ^:private pre-push
  ;; The hook reads the refs from its input, as Git would give them.
  "printf '%s\\n' \"$1\" > \"$HOME/refs\" && git hook run --ignore-missing --to-stdin=\"$HOME/refs\" pre-push -- \"$2\" \"$3\"")

(defn- run-pre-push! [{:keys [workspace approve] :as session} remote url refs on-host?]
  (if on-host?
    (let [file (doto (File/createTempFile "parensail-refs" nil) (spit (str refs "\n")))]
      (try
        (host/approve! approve {:hook "pre-push" :cwd workspace})
        (let [{:keys [exit err stdout]} (execute workspace ["git" "hook" "run" "--ignore-missing" (str "--to-stdin=" file)
                                                            "pre-push" "--" remote url])]
          (when-not (zero? exit) (fail! (str "Not pushed. The pre-push hook failed:\n" (str/trim (str stdout err))))))
        (finally (.delete file))))
    (let [{:keys [exit out err]} (host/project (dissoc session :progress!) "/bin/sh" "-c" pre-push "sh" refs remote url)]
      (when-not (zero? exit)
        (fail! (str "Not pushed. The pre-push hook failed in the sandbox:\n" (str/trim (str out err))
                    "\nCorrect what it reports. Only if it failed because the sandbox is offline, use {:host-hook true}."))))))

(def ^:private none (apply str (repeat 40 "0")))

(defn push!
  "Pushes one branch to the branch of the same name. A new commit on a task
  branch needs no consent. The default branch and a rewritten branch do."
  [{:keys [approve] :as session} {:strs [branch remote force host-hook dir]}]
  (when-not (every? #(or (nil? %) (string? %)) [branch remote]) (fail! "Give :branch and :remote as text."))
  (let [workspace (host/directory session dir)
        session (assoc session :workspace workspace)
        _ (check-config! workspace (some-> (:dirs session) deref))
        remote (remote! workspace remote)
        branch (or branch (output workspace "symbolic-ref" "--quiet" "--short" "HEAD")
                   (fail! "Not on a branch. Give :branch."))
        ref (str "refs/heads/" branch)
        _ (when-not (output workspace "check-ref-format" "--branch" branch) (fail! "Invalid branch name."))
        commit (or (output workspace "rev-parse" "--verify" "--quiet" (str ref "^{commit}")) (fail! "No such branch."))
        {:keys [default head] before :commit} (remote-state workspace remote branch)
        rewrite? (boolean (and before (not (zero? (:exit (git workspace "merge-base" "--is-ancestor" before commit))))))
        shared? (contains? (into #{"main" "master"} (some-> default list)) branch)
        ;; This can differ from the URL that the server's state came from.
        url (output workspace "remote" "get-url" "--push" remote)]
    (cond
      (= before commit) {:pushed false :branch branch :commit commit :note "The remote already has this commit."}
      (and rewrite? (not force))
      (fail! "The remote branch has commits that this branch does not. Use (git/fetch) and rebase, or ask with {:force true}.")
      :else
      (do
        (host/approve! approve {:push branch :remote remote :url url :commit commit :before before
                                :rewrite? rewrite? :routine? (not (or shared? rewrite?))
                                ;; Compare with commits that the server named.
                                :changes (output workspace "log" "--oneline" "--no-decorate" "-20"
                                                 (if-let [base (or before head)] (str base ".." commit) commit))})
        (run-pre-push! session remote url (str ref " " commit " " ref " " (or before none)) (true? host-hook))
        (contact workspace "push" "--no-verify" "--porcelain"
                 (str "--force-with-lease=" ref ":" (or before ""))
                 remote (str (when rewrite? "+") commit ":" ref))
        {:pushed true :branch branch :commit commit :remote remote}))))

(defn fetch!
  "Updates the local copy of a configured remote's branches."
  [session {:strs [remote dir]}]
  (let [workspace (host/directory session dir)
        _ (check-config! workspace (some-> (:dirs session) deref))
        remote (remote! workspace remote)]
    (contact workspace "fetch" "--no-auto-maintenance" "--prune" "--no-write-fetch-head" remote)
    {:fetched remote}))

;; Worktrees of agents

(defn- heads
  "The commit of each local branch by name."
  [workspace]
  (into {} (map #(let [[commit name] (str/split % #" " 2)] [name commit]))
        (lines (output workspace "for-each-ref" "--format=%(objectname) %(refname:lstrip=2)" "refs/heads"))))

(defn add-worktree!
  "Checks a branch out below parent, or HEAD on a new branch of that name. Returns
  what finish-worktree! needs: the new :dir, its :name in Git, its :branch and
  :base, and the :heads of all branches before."
  [workspace parent branch]
  (check-config! workspace)
  (let [before (heads workspace)
        base (or (before branch)
                 (output workspace "rev-parse" "--verify" "--quiet" "HEAD^{commit}")
                 (fail! "An agent that writes needs a Git repository with a commit."))
        dir (str (io/file parent (.getName (io/file workspace))))
        {:keys [exit err]} (if (before branch)
                             (git workspace "worktree" "add" "--quiet" dir branch)
                             (git workspace "worktree" "add" "--quiet" "--no-track" "-b" branch dir base))]
    (when-not (zero? exit) (fail! (str "Git: " (str/trim (str err)))))
    {:dir (.getCanonicalPath (io/file dir)) :branch branch :base base :heads before
     ;; Read this before an agent can change the file.
     :name (.getName (io/file (str/trim (str/replace-first (slurp (io/file dir ".git")) "gitdir: " ""))))}))

(defn- commit-of [workspace name]
  (output workspace "rev-parse" "--verify" "--quiet" (str name "^{commit}")))

(defn- left-commits
  "The commits that a worktree had checked out at its end, or when it went to
  another branch or commit. An amended or rebased commit is not one of these."
  [workspace name]
  (let [head (str "worktrees/" name "/HEAD")
        moves (map #(str/split % #"\t" 2) (lines (output workspace "log" "--walk-reflogs" "--format=%H%x09%gs" head "--")))]
    (->> (partition 2 1 moves)
         (keep (fn [[[_ action] [before]]] (when (str/starts-with? (str action) "checkout: moving from ") before)))
         (cons head)
         (keep #(commit-of workspace %))
         distinct
         ;; The caller removes the record next.
         vec)))

(defn- rescue!
  "Puts a commit that no branch has on the agent's branch, or on a new one."
  [workspace branch commit]
  (let [tip (commit-of workspace (str "refs/heads/" branch))
        next? (or (nil? tip) (zero? (:exit (git workspace "merge-base" "--is-ancestor" tip commit))))]
    ;; Git refuses to move a branch that a worktree has checked out.
    (when-not (and next? (zero? (:exit (git workspace "branch" "--force" branch commit))))
      (let [free (first (remove #(commit-of workspace (str "refs/heads/" %)) (map #(str branch "-" %) (iterate inc 2))))]
        (git workspace "branch" free commit)))))

(defn finish-worktree!
  "Removes Git's record of a worktree whose directory is gone. Returns what its
  agent committed, as :branch, :commits and :files, and the same for each other
  branch in :also. A commit that no branch has, for example from a detached HEAD,
  gets one. This must not delete files: a process that an agent left behind could
  replace a directory with a link."
  [workspace {:keys [dir name base branch] before :heads}]
  (check-config! workspace)
  (let [left (left-commits workspace name)
        _ (when-not (.exists (io/file dir))
            (git workspace "worktree" "remove" "--force" "--force" dir))
        loose (set (when (seq left)
                     (lines (apply output workspace "rev-list" (concat left ["--not" base "--branches" "--remotes" "--tags"])))))
        tips (when-let [lost (seq (filter loose left))] (lines (apply output workspace "merge-base" "--independent" lost)))
        _ (run! #(rescue! workspace branch %) tips)
        changed (into {} (remove (fn [[name commit]] (= commit (before name)))) (heads workspace))
        ;; What other branches had is not the work of this agent.
        known (concat ["--not" base] (keep before (keys changed)) (map #(str "--exclude=" %) (keys changed)) ["--branches" "--remotes"])
        mine (concat (when (changed branch) [branch])
                     (for [[name commit] (sort changed) :when (and (not= name branch) (some #{commit} (concat left tips)))] name))
        [main & also] (keep (fn [name]
                              (let [commits (lines (apply output workspace "log" "--reverse" "--format=%h %s" (str "refs/heads/" name) known))]
                                (when (seq commits)
                                  {:branch name :commits commits
                                   :files (lines (output workspace "diff" "--stat=100" "--no-ext-diff" "--no-textconv" (str base "...refs/heads/" name)))})))
                            mine)]
    (when-not (or (before branch) (some #(= branch (:branch %)) (cons main also)))
      (git workspace "branch" "--delete" "--force" branch))
    (cond-> (merge {:branch nil :commits [] :files []} main {:base (subs base 0 9)})
      (seq also) (assoc :also (vec also)))))

(defn delete-merged!
  "Deletes a branch whose commits are in HEAD. Returns whether it is gone."
  [workspace branch]
  (check-config! workspace)
  (git workspace "branch" "--quiet" "--delete" branch)
  (nil? (output workspace "rev-parse" "--verify" "--quiet" (str "refs/heads/" branch))))

(defn operations [session]
  {"git/push"
   {:usage (str "(git/push) or (git/push {:branch name :remote name :force true}) pushes commits with the user's credentials."
                " Task branches need no approval; the default branch and rewritten history do. Runs the pre-push hook."
                " For an added directory, give its path as :dir.")
    :invoke (fn ([] (push! session {})) ([options] (push! session options)))}
   "git/fetch"
   {:usage (str "(git/fetch) updates remote branches. Commit, branch, rebase and merge with plain git in the sandbox."
                " If a commit hook needs the network, use (host/run \"git\" \"commit\" ...).")
    :invoke (fn ([] (fetch! session {})) ([options] (fetch! session options)))}})
