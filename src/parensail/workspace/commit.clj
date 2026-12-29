(ns parensail.workspace.commit
  "Commits only what this chat changed, in a checkout that other agents and the
  person use at the same time. The writes of the chat are known exactly. What else
  changed while a program of it ran could be its work, so that is a question. The
  commit comes from an index of its own: files and staged changes of others stay."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.security.policy :as policy]
            [parensail.session.ledger :as ledger]
            [parensail.workspace.authorship :as authorship]
            [parensail.workspace.host :as host])
  (:import [java.io ByteArrayOutputStream DataInputStream File InputStream]
           [java.nio ByteBuffer]
           [java.nio.charset CharacterCodingException StandardCharsets]
           [java.nio.file FileSystems Files Path]
           [java.security MessageDigest]
           [java.util HexFormat]))

(defn- fail [& text] (throw (ex-info (apply str text) {})))

(defn- digest [text]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-1") (.getBytes ^String text StandardCharsets/UTF_8))))

(defn- text-of
  "The text of UTF-8 bytes, or nil for anything else."
  [^bytes data]
  (when data
    (try (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data)))]
           (when-not (str/includes? text "\u0000") text))
         (catch CharacterCodingException _ nil))))

;; What the chat did

(def ^:private kept-files 1000)
(def ^:private kept-runs 500)

(defn open
  "The writes of a chat, with those that its ledger has."
  [ledger]
  {:ledger ledger
   :files (atom (into {} (map (juxt :path identity)) (vals (ledger/entries ledger :writes))))
   :runs (atom []) :left (atom #{})})

(defn- keep! [{:keys [ledger files]} path record]
  (swap! files assoc path record)
  (ledger/put! ledger :writes (digest path) record))

(defn- forget! [{:keys [ledger files]} path]
  (swap! files dissoc path)
  (ledger/remove! ledger :writes (digest path)))

(defn- modified [^File file]
  (when (.exists file) (.lastModified file)))

(defn- committed-text [dir path]
  (let [{:keys [exit stdout]} (host/inspect {:workspace dir :read-stdout (fn [^InputStream in] (.readAllBytes in))}
                                            "git" "--no-pager" "cat-file" "blob" (str "HEAD:./" (subs path (inc (count dir)))))]
    (when (zero? exit) (text-of stdout))))

(defn record!
  "Remembers that the chat replaced the text of a file. before is nil for a new one."
  [{:keys [files] :as journal} {:keys [workspace dirs]} path before after]
  (when-let [dir (some #(when (str/starts-with? path (str % "/")) %) (sort-by (comp - count) (cons workspace (some-> dirs deref))))]
    (locking files
      (let [record (or (get @files path) (assoc (authorship/blank (committed-text dir path)) :path path))]
        (keep! journal path (assoc (authorship/wrote record before after) :path path :at (modified (io/file path)))))
      (doseq [[path] (drop kept-files (sort-by (comp - #(or % 0) :at val) @files))] (forget! journal path)))))

(defn ran!
  "Remembers when a program of the chat ran, with a label for it."
  [{:keys [runs]} label from to]
  (swap! runs #(vec (take-last kept-runs (conj % {:label label :from from :to to})))))

(defn during
  "Runs what can write files that nothing records, and remembers when that was."
  [journal label run]
  (let [from (System/currentTimeMillis)]
    (try (run)
         (finally (when journal (ran! journal label from (System/currentTimeMillis)))))))

(defn- run-at
  "What ran when a file changed. Of a file that is gone, its directory knows the time."
  [{:keys [runs]} ^File file]
  (when-let [at (modified (if (.exists file) file (.getParentFile file)))]
    (some (fn [{:keys [from to label]}] (when (<= from at to) label)) (rseq @runs))))

;; Git. All of it runs in the sandbox, because filters and hooks belong to the project.

(defn- run [session dir options & args]
  (apply host/project (merge (dissoc session :progress! :log) options) (concat args [{"dir" dir}])))

(defn- git! [session dir options & args]
  (let [{:keys [exit out err stdout]} (apply run session dir options "git" "--no-pager" "--literal-pathspecs" "-c" "core.quotePath=false" args)]
    (when-not (zero? exit) (fail "Git: " (str/trim (str out err))))
    (or stdout out)))

(defn- bytes-of [text] (.getBytes ^String text StandardCharsets/UTF_8))

(def ^:private absent #"0+")

(defn- side [mode oid] (when-not (re-matches absent mode) {:mode mode :oid oid}))

(defn- status-entry [record]
  (case (first record)
    \1 (let [[_ _ sub head-mode index-mode mode head index path] (str/split record #" " 9)]
         {:path path :head (side head-mode head) :index (side index-mode index)
          :mode (when-not (re-matches absent mode) mode) :submodule? (str/starts-with? sub "S")})
    \u (fail "This checkout has unresolved conflicts. Resolve them first, and then finish with plain git.")
    \? {:path (subs record 2) :untracked? true}
    nil))

(defn- file-mode [^File file]
  (cond (Files/isSymbolicLink (.toPath file)) "120000"
        (.canExecute file) "100755"
        :else "100644"))

(defn- status
  "The commit that is checked out, and each file that differs from it or is staged."
  [session dir]
  (let [records (str/split (git! session dir {:read-stdout slurp} "status" "--porcelain=v2" "-z" "--branch" "--no-ahead-behind" "--no-renames"
                                 "--untracked-files=all" "--ignore-submodules=dirty")
                           #"\u0000")
        head (some #(second (re-matches #"# branch.oid ([0-9a-f]+)" %)) records)
        entries (keep status-entry (remove str/blank? records))]
    {:head head
     :entries (vec (for [[path found] (group-by :path entries)
                         :let [{:keys [untracked?] :as entry} (apply merge found)
                               file (io/file dir path)]
                         ;; Git shows another repository in this one as a directory.
                         :when (not (str/ends-with? path "/"))]
                     (cond-> (assoc entry :file file) untracked? (assoc :mode (file-mode file)))))}))

(defn- read-objects
  "The bytes of Git objects by ID."
  [session dir oids]
  (when (seq oids)
    (git! session dir {:input (bytes-of (str (str/join "\n" oids) "\n"))
                       :read-stdout (fn [^InputStream in]
                                      (let [in (DataInputStream. in)
                                            header (fn [] (let [line (ByteArrayOutputStream.)]
                                                            (loop [c (.read in)] (when-not (or (neg? c) (= 10 c)) (.write line c) (recur (.read in))))
                                                            (str line)))]
                                        (loop [found {}]
                                          (let [[oid _ size] (str/split (header) #" ")]
                                            (if-not size
                                              found
                                              (let [data (.readNBytes in (parse-long size))]
                                                (.read in)
                                                (recur (assoc found oid data))))))))}
          "cat-file" "--batch")))

(defn- store-text! [session dir text]
  (str/trim (git! session dir {:input (bytes-of text)} "hash-object" "-w" "--stdin")))

(defn- with-objects
  "Adds the :oid that the content of each file has in Git, after its filters."
  [session dir entries]
  (let [regular? #(and (:mode %) (str/starts-with? (:mode %) "100"))
        files (filter regular? entries)
        oids (when (seq files)
               (when-let [odd (some #(when (str/includes? (:path %) "\n") (:path %)) files)]
                 (fail "Commit " (pr-str odd) " with plain git, because its name has a line break."))
               (zipmap (map :path files)
                       (str/split-lines (git! session dir {:input (bytes-of (str/join (map #(str (:path %) "\n") files))) :read-stdout slurp}
                                              "hash-object" "-w" "--stdin-paths"))))]
    (mapv (fn [{:keys [path mode ^File file submodule?] :as entry}]
            (cond (oids path) (assoc entry :oid (oids path))
                  submodule? entry
                  (= "120000" mode) (assoc entry :oid (store-text! session dir (str (Files/readSymbolicLink (.toPath file)))))
                  :else entry))
          entries)))

;; Whose each part of a change is

(defn- whole
  "A change that only makes sense as a whole."
  [entry verdict why]
  [(assoc (select-keys entry [:path]) :id "all" :verdict verdict :why why)])

(def ^:private reasons
  {:other "not written by you" :format "only a new layout of committed lines"
   :unsure "your lines were changed again by somebody else, or you changed theirs"})

(defn- line-parts [{:keys [path]} rows]
  (first (reduce (fn [[found seen] rows]
                   (let [text (str/join (map #(str (:sign %) (:text %)) rows))
                         n (get seen text 0)
                         {:keys [verdict part]} (first rows)]
                     [(conj found {:path path :id (subs (digest (str path "\n" n "\n" text)) 0 6) :part part :verdict verdict :why (reasons verdict)
                                   :added (count (filter #(= "+" (:sign %)) rows)) :removed (count (filter #(= "-" (:sign %)) rows))
                                   :diff (str/join (map #(str (:sign %) (str/trim-newline (:text %)) "\n") rows))})
                      (assoc seen text (inc n))]))
                 [[] {}] (partition-by :part (filter :part rows)))))

(defn- in-doubt
  "What nobody is known to have written, but changed while a program of ours ran."
  [{:keys [files left] :as journal} {:keys [path ^File file]} parts]
  (let [ours? (= (modified file) (:at (get @files (str file))))
        label (when-not ours? (run-at journal file))]
    (mapv (fn [{:keys [id verdict] :as part}]
            (cond (@left [path id]) (assoc part :verdict :other :why "left out before")
                  (and label (#{:other :format} verdict)) (assoc part :verdict :unsure :why (str "changed while you ran " (pr-str label)))
                  :else part))
          parts)))

(defn- with-parts
  "Adds the :parts of a change, and its :rows if it is a text with several."
  [{:keys [files] :as journal} objects {:keys [file head oid mode] :as entry}]
  (let [key (str file)
        record (get @files key)
        before (when head (text-of (objects (:oid head))))
        after (when oid (text-of (objects oid)))
        seen (when (and after (or before (nil? head))) (authorship/observed (or record (authorship/blank before)) before after))
        rows (when seen (authorship/rows seen))]
    (when (and record seen) (keep! journal key (merge record seen)))
    (assoc entry :rows rows
           :parts (in-doubt journal entry
                            (cond (some :part rows) (line-parts entry rows)
                                  (and record seen (nil? head)) (whole entry :mine nil)
                                  (nil? mode) (whole entry :other "deleted, not by a recorded write")
                                  :else (whole entry :other (:other reasons)))))))

(defn- matcher
  "Matches a path itself, or a pattern such as src/**."
  [pattern]
  (when-not (and (string? pattern) (not (str/blank? pattern))) (fail "Name paths or patterns as text, such as \"src/**\"."))
  (let [glob (.getPathMatcher (FileSystems/getDefault) (str "glob:" pattern))]
    #(or (= pattern %) (.matches glob (Path/of % (make-array String 0))))))

(defn- draft
  "Every change of the checkout with its parts. named? tells of which files the
  parts matter although this chat did not write them."
  [{:keys [files] :as journal} session dir named?]
  (let [{:keys [head entries]} (status session dir)
        read? (fn [{:keys [path file submodule?]}] (and (not submodule?) (or (contains? @files (str file)) (named? path))))
        entries (concat (with-objects session dir (filter read? entries)) (remove read? entries))
        objects (or (read-objects session dir (distinct (mapcat (fn [{:keys [oid head] :as entry}] (when (and oid (read? entry)) (remove nil? [oid (:oid head)]))) entries))) {})
        same? (fn [{:keys [oid mode head]}] (and oid (= [mode oid] ((juxt :mode :oid) head))))
        changed (into [] (comp (remove same?) (map #(if (read? %) (with-parts journal objects %)
                                                        (assoc % :parts (in-doubt journal % (whole % :other (:other reasons))))))) entries)
        open (into #{} (map (comp str :file)) changed)]
    ;; What is committed or taken back needs no record.
    (doseq [path (keys @files) :when (and (str/starts-with? path (str dir "/")) (not (open path)))] (forget! journal path))
    {:head head :entries (vec (sort-by :path changed))}))

;; Decisions

(defn- decisions
  "A function from a part to whether these choices name it. A choice is a path, a
  pattern, or a path with the IDs of parts."
  [choices entries option]
  (when-not (or (nil? choices) (sequential? choices)) (fail "Give " option " as a vector."))
  (let [tests (vec (for [choice choices
                         :let [[pattern & ids] (if (string? choice) [choice] choice)
                               matches? (matcher pattern)
                               known (into #{} (comp (filter #(matches? (:path %))) (mapcat :parts) (map :id)) entries)]]
                     (do (when (empty? known) (fail "No change matches " (pr-str pattern) "."))
                         (when-let [unknown (first (remove known ids))]
                           (fail pattern " has no part " (pr-str unknown) " now. Look at (git/draft " (pr-str pattern) ") again."))
                         (fn [{:keys [path id]}] (and (matches? path) (or (empty? ids) (some #{id} ids)))))))]
    (fn [part] (boolean (some #(% part) tests)))))

(defn- decide
  "Adds to each part its :choice: :take, :leave or, if somebody must decide, :open."
  [{:keys [entries] :as draft} {:strs [take leave only]}]
  (let [take? (decisions take entries ":take")
        leave? (decisions leave entries ":leave")
        scope? (if only (decisions only entries ":only") (constantly true))
        choice (fn [{:keys [verdict] :as part}]
                 (cond (leave? part) :leave
                       (take? part) :take
                       (not (scope? part)) :leave
                       (= :mine verdict) :take
                       (= :unsure verdict) :open
                       :else :leave))]
    (assoc draft
           :left (into #{} (comp (mapcat :parts) (filter leave?) (map (juxt :path :id))) entries)
           :entries (mapv (fn [entry] (update entry :parts (partial mapv #(assoc % :choice (choice %))))) entries))))

(defn- named [{:strs [take leave]}]
  (let [tests (mapv #(matcher (if (string? %) % (first %))) (concat take leave))]
    (fn [path] (boolean (some #(% path) tests)))))

(defn- clipped [text limit]
  (if (> (count text) limit) (str (subs text 0 limit) "\n…") text))

(defn- shown [{:keys [path id why diff]}]
  (cond-> {:path path :id id :why why} diff (assoc :diff (clipped diff 1500))))

(defn- chosen [entries choice] (filter #(= choice (:choice %)) (mapcat :parts entries)))

(defn- summary [{:keys [entries]}]
  (let [open (chosen entries :open)
        left (for [{:keys [path parts]} entries
                   :let [out (filter #(= :leave (:choice %)) parts)] :when (seq out)]
               {:path path :why (str/join "; " (distinct (map :why out)))})]
    (cond-> {:yours (vec (for [{:keys [path parts]} entries
                               :let [taken (filter #(= :take (:choice %)) parts)] :when (seq taken)]
                           (cond-> {:path path}
                             (some :part taken) (assoc :lines (str "+" (reduce + (map :added taken)) " -" (reduce + (map :removed taken))))
                             (not= (count taken) (count parts)) (assoc :part-of-file true))))}
      (seq open) (assoc :undecided (mapv shown (take 20 open)))
      (seq left) (assoc :left-out (vec (take 40 left)))
      (> (count left) 40) (assoc :also-left-out (- (count left) 40)))))

;; The commit

(defn- change
  "The index entry of a file with the taken parts, or nil if nothing of it is taken."
  [session dir {:keys [path head index mode oid parts rows submodule?]}]
  (let [taken (filter #(= :take (:choice %)) parts)]
    (when (seq taken)
      (when submodule? (fail "Commit the submodule " (pr-str path) " with plain git."))
      (merge {:path path :before (:oid head) :staged index}
             (if (= (count taken) (count parts))
               {:mode mode :oid oid}
               {:mode (:mode head mode) :oid (store-text! session dir (authorship/choose rows (into #{} (map :part) taken)))})))))

(def ^:private none (str/join (repeat 40 "0")))

(defn- index-lines [changes]
  (bytes-of (str/join (for [{:keys [path mode oid]} changes] (str (or mode "0") " " (or oid none) "\t" path "\u0000")))))

(def ^:private commit-script
  "Arguments: the parent or nothing, the message, and the first line of it. HEAD
  moves only from that parent, so a commit that somebody made meanwhile stays."
  "for state in MERGE_HEAD CHERRY_PICK_HEAD REVERT_HEAD rebase-merge rebase-apply; do
     [ ! -e \"$(git rev-parse --git-path $state)\" ] || exit 76
   done
   GIT_INDEX_FILE=$HOME/index; export GIT_INDEX_FILE
   if [ -n \"$1\" ]; then git read-tree \"$1\"; else git read-tree --empty; fi || exit 1
   git update-index -z --index-info || exit 1
   git hook run --ignore-missing pre-commit >&2 || exit 1
   printf '%s\\n' \"$2\" | git stripspace > \"$HOME/message\"
   git hook run --ignore-missing prepare-commit-msg -- \"$HOME/message\" message >&2 || exit 1
   git hook run --ignore-missing commit-msg -- \"$HOME/message\" >&2 || exit 1
   tree=$(git write-tree) || exit 1
   sign=; [ \"$(git config --type=bool --get commit.gpgsign)\" != true ] || sign=-S
   commit=$(git commit-tree $sign ${1:+-p \"$1\"} -F \"$HOME/message\" \"$tree\") || exit 1
   git update-ref -m \"commit: $3\" HEAD \"$commit\" \"${1:-$4}\" || {
     [ \"$(git rev-parse --verify --quiet HEAD)\" = \"$1\" ] && exit 1
     exit 75
   }
   unset GIT_INDEX_FILE
   git hook run --ignore-missing post-commit >&2
   echo \"$commit\"")

(defn- staged
  "What the index of the checkout has for these paths now."
  [session dir paths]
  (into {} (for [record (str/split (apply git! session dir {:read-stdout slurp} "ls-files" "--stage" "-z" "--" paths) #"\u0000")
                 :let [[_ mode oid path] (re-matches #"(?s)(\d+) ([0-9a-f]+) \d\t(.*)" record)] :when path]
             [path {:mode mode :oid oid}])))

(defn- restage!
  "Brings the index of the checkout to the new commit. Where somebody has staged
  something else, their staged change stays, on top of what is committed now.
  Returns the paths where that was not possible."
  [session dir changes]
  (let [now (staged session dir (map :path changes))
        merged (vec (for [{:keys [path before oid mode] :as change} changes
                          :let [index (now path)
                                merge! #(run session dir nil "git" "merge-file" "--object-id" "--quiet" (:oid index) before oid)]]
                      (cond
                        (= (:oid index) before) change
                        (= (:oid index) oid) nil
                        (and before oid index)
                        (let [{:keys [exit out]} (merge!)]
                          (if (zero? exit) {:path path :mode mode :oid (str/trim out)} {:conflict path}))
                        :else {:conflict path})))
        entries (remove #(or (nil? %) (:conflict %)) merged)]
    (when (seq entries)
      ;; Another program can hold the lock of the index for a moment.
      (loop [tries 10]
        (let [{:keys [exit out err]} (run session dir {:input (index-lines entries)} "git" "update-index" "-z" "--index-info")]
          (when-not (zero? exit)
            (when (zero? tries) (fail "The commit is made, but its files look staged in reverse, because Git cannot update the index: " (str/trim (str out err))
                                      " Then use git reset -- with these paths: " (str/join " " (map :path entries))))
            (Thread/sleep 200)
            (recur (dec tries))))))
    (vec (keep :conflict merged))))

(defn- message [subject body]
  (when-not (and (string? subject) (not (str/blank? subject)) (not (str/includes? subject "\n"))) (fail "Give a title of one line."))
  (when-not (or (nil? body) (string? body) (and (sequential? body) (every? string? body))) (fail "Give :body as text or as a vector of lines."))
  (str subject (when (seq body) (str "\n\n" (if (string? body) body (str/join "\n" body))))))

(defn- check-options! [options known]
  (when-let [unknown (first (remove known (keys options)))] (fail "Unknown option " (pr-str unknown) ". Use " (str/join ", " (sort known)) ".")))

(defn- directory! [session {:strs [dir]}]
  (let [dir (host/directory session dir)
        top (str/trim (git! session dir nil "rev-parse" "--show-toplevel"))]
    (when-not (= dir top) (fail "This works at the top of a checkout, which is " top ". Ask for it with (project/add-dir path) and give it as :dir."))
    dir))

(defn- commit! [{:keys [writes command-policy] :as session} subject options]
  (check-options! options #{"body" "take" "leave" "only" "dir"})
  (let [text (message subject (get options "body"))
        dir (directory! session options)]
    (policy/command! command-policy dir ["git" "commit" "-m" text])
    (loop [tries 5]
      (let [{:keys [head entries left] :as decided} (decide (draft writes session dir (named options)) options)
            open (chosen entries :open)]
        (when (seq open)
          (fail "Not committed. Parensail cannot tell whose these changes are:\n"
                (str/join "\n" (for [{:keys [path id why diff]} (take 20 open)] (str (pr-str [path id]) " " why (when diff (str "\n" (clipped diff 800))))))
                (when (> (count open) 20) (str "\n… " (- (count open) 20) " more"))
                "\nDecide from what you did: add :take or :leave with a vector of these. Ask the user if you do not know."))
        (let [changes (into [] (comp (keep #(change session dir %)) (remove #(= (:before %) (:oid %) (when-not (:oid %) :gone)))) entries)
              _ (when (empty? changes) (fail "Nothing to commit: no uncommitted change is known as yours. (git/draft) shows the others."))
              {:keys [exit out err]} (run session dir {:input (index-lines changes)} "/bin/sh" "-c" commit-script "sh" (or head "") text subject none)]
          (case (long exit)
            0 (let [conflicts (restage! session dir changes)]
                (swap! (:left writes) into left)
                (cond-> (assoc (dissoc (summary decided) :undecided :yours)
                               :commit (last (str/split-lines (str/trim out))) :subject subject :files (mapv :path changes))
                  (seq conflicts) (assoc :note (str "Somebody has staged another version of " (str/join ", " conflicts) ". It stays staged and lacks this commit."))))
            75 (if (pos? tries) (recur (dec tries)) (fail "Not committed, because others commit here all the time. Try again."))
            76 (fail "Not committed: a merge, rebase, cherry-pick or revert is under way. Finish that with plain git.")
            (fail "Not committed. Git or a hook refused it:\n" (clipped (str/trim (str out err)) 6000))))))))

(defn- show-draft [{:keys [writes] :as session} path options]
  (check-options! options #{"take" "leave" "only" "dir"})
  (let [dir (directory! session options)
        wanted? (if path (matcher path) (constantly false))
        named? (named options)
        decided (decide (draft writes session dir #(or (wanted? %) (named? %))) options)]
    (if-not path
      (summary decided)
      (let [parts (mapcat :parts (filter #(wanted? (:path %)) (:entries decided)))]
        (when (empty? parts) (fail "No change matches " (pr-str path) "."))
        (vec (for [{:keys [choice verdict] :as part} (take 60 parts)]
               (assoc (shown part) :why (if (= :mine verdict) "yours" (:why part)) :commit (= :take choice))))))))

(defn operations [session]
  {"git/commit"
   {:usage (str "(git/commit \"Title\") commits what you changed and nothing else, also while the user or other agents work in the same checkout, and also"
                " after a formatter. Use it instead of git add and git commit. Options: :body text, :only [\"src/**\"] for one of several commits,"
                " :take and :leave [\"path\" [\"path\" \"id\"]] to decide about changes that it asks about, such as files that a program of yours wrote; :dir.")
    :invoke (fn ([subject] (commit! session subject {})) ([subject options] (commit! session subject options)))}
   "git/draft"
   {:usage (str "(git/draft) what git/commit would take: :yours, :undecided and :left-out. (git/draft \"path\") the parts of one file with their IDs."
                " A last map has the options of git/commit.")
    :invoke (fn ([] (show-draft session nil {}))
              ([path] (if (map? path) (show-draft session nil path) (show-draft session path {})))
              ([path options] (show-draft session path options)))}})
