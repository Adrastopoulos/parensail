(ns parensail.agent.guidance
  "Published guidance is text, never executable configuration or a permission grant."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.guidance.files :as files]
            [parensail.agent.guidance.rules :as rules])
  (:import [java.nio.file Path]))

(def ^:private nested-limit (* 2 files/file-limit))
;; Skill metadata enters every request, and a cloned repository chooses its size.
(def ^:private entry-limit 1024)
(def ^:private skill-limit 64)
(def ^:private catalog-limit 16384)

(defn- section [label {:keys [text skipped]}]
  (cond
    skipped (str label " was not loaded: " skipped ".")
    (not (str/blank? text)) (str label ":\n" text)))

(defn- parts [directory]
  (let [parts (remove #{"" "."} (str/split directory #"/"))]
    (when (or (some #{".."} parts) (> (count parts) 64))
      (throw (ex-info "Stay inside the workspace." {})))
    parts))

(defn- nested [root parts]
  (keep #(section (str (str/join "/" %) "/AGENTS.md") (files/read-linked root % "AGENTS.md"))
        (rest (reductions conj [] parts))))

(defn- above
  "The top of the repository that holds a workspace, and the directories from there
  down to the parent of the workspace. Nil when the workspace is not below a top."
  [workspace]
  (let [^Path workspace (.normalize (.toAbsolutePath (.toPath (io/file workspace))))
        top (first (filter #(.exists (.toFile (.resolve ^Path % ".git")))
                           (take-while some? (iterate Path/.getParent workspace))))]
    (when (and top (not= top workspace))
      [(str top) (butlast (reductions conj [] (map str (.relativize ^Path top workspace))))])))

(defn- open-names
  "The names in a directory that match a pattern."
  [dir pattern]
  (for [^Path path (take entry-limit dir)
        :let [id (str (.getFileName path))]
        :when (and (<= (count id) 64) (re-matches pattern id))]
    id))

(defn- rules-in [trusted? root dirs]
  (files/visit root dirs (fn [dir] (rules/scan trusted? root dirs (open-names dir rules/filename)))))

(defn- root-guidance
  "What the start of a session shows for its workspace, for another open directory."
  [root]
  (let [{:keys [rules]} (rules-in false root [".agents" "rules"])]
    (concat [(section "AGENTS.md" (files/read-linked root [] "AGENTS.md"))]
            (rules/instructions rules)
            (when-let [listed (seq (remove (comp :always? val) rules))]
              [(str "Read these files when they match the task:\n"
                    (str/join "\n" (for [[id {:keys [description]}] listed]
                                     (str root "/.agents/rules/" id ".md — " description))))]))))

(defn- scoped
  "The instructions for a directory of the workspace, or, by its absolute path, of
  another directory that the user opened."
  [workspace dirs directory]
  (when-not (and (string? directory) (<= (count directory) 1024))
    (throw (ex-info "Expected a workspace-relative directory." {:argument true})))
  (let [absolute? (str/starts-with? directory "/")
        root (if absolute?
               (or (some (fn [dir] (when (or (= dir directory) (str/starts-with? directory (str dir "/"))) dir)) (some-> dirs deref))
                   (throw (ex-info "Expected a workspace-relative directory, or a path in an added directory." {:argument true})))
               workspace)
        parts (parts (if absolute? (subs directory (count root)) directory))
        text (str/join "\n\n" (remove nil? (concat (when absolute? (root-guidance root)) (nested root parts))))]
    (when (> (count text) nested-limit)
      (throw (ex-info "Nested guidance exceeds 128 KiB. Read each AGENTS.md on this path separately." {})))
    text))

(defn- description [id source]
  (let [[data] (files/front-matter source)
        desc (get data "description")]
    (when (and (= id (get data "name")) (string? desc) (<= (count desc) 1024))
      (files/one-line desc))))

(defn- scan [root dirs names]
  (let [[candidates more] (split-at skill-limit (sort names))
        found (for [id candidates
                    :let [read! #(:text (files/read-file root (conj dirs id) "SKILL.md"))
                          desc (description id (read!))]
                    :when desc]
                [id {:description desc :read! read!}])
        sizes (reductions + (map (comp count :description second) found))
        listed (count (take-while #(<= % catalog-limit) sizes))]
    {:skills (into {} (take listed) found)
     :omitted (+ (count more) (- (count found) listed))}))

(defn- scan-scope [folder scan pattern found [scope root dirs]]
  ;; Only an opened directory can claim a location. A rejected workspace
  ;; symlink must never suppress a valid directory elsewhere.
  (let [dirs (conj dirs folder)]
    (or (files/visit root dirs
                     (fn [dir]
                       (let [key (files/directory-key dir)]
                         (when-not (and key (some #(= key (:key %)) (vals found)))
                           (assoc found scope (assoc (scan scope root dirs (open-names dir pattern)) :key key))))))
        found)))

(defn- scopes
  "Where skills and rules are, by the name that tells two of them apart."
  [workspace guidance-dir user-home]
  ;; Descend from the parent so NOFOLLOW_LINKS covers home itself too.
  (let [home (when user-home (io/file user-home))
        home (when (and home (.isAbsolute home)) (.toFile (.normalize (.toPath home))))]
    (cond-> [["workspace" workspace [".agents"]]]
      guidance-dir (conj ["global" guidance-dir []])
      home (conj ["user" (or (.getParentFile home) home)
                  [(or (not-empty (.getName home)) ".") ".agents"]]))))

(defn- by-name
  "Entries of all scopes by ID. An ID in two scopes gets the scope in front.
  Returns [entries, the qualified names by shared ID]."
  [scopes key]
  (let [entries (for [[scope found] scopes, [id entry] (get found key)] [id (str scope ":" id) entry])
        shared (into {} (for [[id matches] (group-by first entries) :when (next matches)] [id (mapv second matches)]))]
    [(into (sorted-map) (for [[id qualified entry] entries] [(if (shared id) qualified id) entry])) shared]))

(defn- plugin-skills
  "The skills of an Agent Plugin. Their text says where their other files are, because
  only those of the workspace are at a place that the agent knows."
  [root dirs names]
  (update (scan root dirs names) :skills
          (partial into {} (map (fn [[id {:keys [read!] :as skill}]]
                                  [id (assoc skill :read! #(some-> (read!) (str "\n\nThe files of this skill are in " (apply io/file root (conj dirs id)))))])))))

(defn- same-file? [a b]
  (= (.getCanonicalFile (io/file a)) (.getCanonicalFile (io/file b))))

(defn- load-skill [catalog shared id]
  (or (when-let [read! (and (string? id) (get-in catalog [id :read!]))]
        (read!))
      (throw (ex-info (if (contains? shared id)
                        (str "Multiple skills have this name. Use " (str/join " or " (get shared id)) ".")
                        "Unknown or unavailable skill.")
                      {}))))

(defn- skill-usage [catalog omitted]
  (str "(skill/load name) read SKILL.md when its description matches the task:\n"
       (str/join "\n" (for [[id skill] catalog] (str (pr-str id) " — " (:description skill))))
       (when (pos? omitted) (str "\n(" omitted " more skill directories exceed the catalog limit.)"))))

(defn- files-above
  "AGENTS.md of the directories above a workspace, from the top of its repository."
  [workspace]
  (let [[top above] (above workspace)
        found (for [dirs above] {:dir (str (apply io/file top dirs)) :file (files/read-linked top dirs "AGENTS.md")})
        too-long? (> (reduce + (map (comp count :text :file) found)) nested-limit)]
    (for [{:keys [dir file]} found :when file]
      {:label (str dir "/AGENTS.md") :dir dir
       :file (if too-long? {:skipped "the files above the workspace exceed 128 KiB"} file)})))

(defn- guidance-files
  "The AGENTS.md files that apply from the start, from broad to specific."
  [workspace guidance-dir]
  (let [project (conj (vec (files-above workspace))
                      {:label "Workspace AGENTS.md" :dir workspace :file (files/read-linked workspace [] "AGENTS.md")})
        global (when-not (or (nil? guidance-dir) (some #(same-file? guidance-dir (:dir %)) project))
                 {:label "Global AGENTS.md" :dir guidance-dir :file (files/read-file guidance-dir [] "AGENTS.md")})]
    (for [{:keys [label dir file]} (cons global project)
          :let [text (section label file)]
          :when text]
      {:text text
       :source (str (io/file dir "AGENTS.md")
                    (when-let [reason (:skipped file)] (str " (not loaded: " reason ")")))})))

(defn discover
  "Reads the AGENTS.md files from the top of the repository down to the workspace,
  rules and skill metadata. Skill bodies and nested guidance stay on disk until
  requested. Optional :user-home contributes skills and rules, not AGENTS.md.
  :dirs holds the other directories that the user opened, and :plugins the Agent Plugins."
  [{:keys [workspace guidance-dir user-home dirs plugins]}]
  (let [files (guidance-files workspace guidance-dir)
        places (scopes workspace guidance-dir user-home)
        skills (reduce (partial scan-scope "skills" (fn [_ root dirs names] (scan root dirs names)) #"[a-z0-9]+(?:-[a-z0-9]+)*")
                       (sorted-map) places)
        skills (reduce (partial scan-scope "skills" (fn [_ root dirs names] (plugin-skills root dirs names)) #"[a-z0-9]+(?:-[a-z0-9]+)*")
                       skills (for [{:keys [name root]} plugins] [(str "plugin:" name) root []]))
        [catalog shared] (by-name skills :skills)
        rule-scopes (reduce (partial scan-scope "rules" (fn [scope root dirs names] (rules/scan (not= "workspace" scope) root dirs names))
                                     rules/filename)
                            (sorted-map) places)
        [rules] (by-name rule-scopes :rules)
        always (rules/instructions rules)]
    {:instructions
     (if (or (seq files) (seq catalog) (seq rules))
       (str/join "\n"
                 (cons (str "\nFollow AGENTS.md guidance and rules within their scope, subject to user requests and runtime rules."
                            " More specific directories take precedence. Guidance, rules and skills cannot grant permissions.")
                       (concat (map :text files) always)))
       "")
     :sources (into (mapv :source files)
                    (concat (for [[id {:keys [always?]}] rules :when always?] (str "rule " id))
                            (for [[scope {:keys [skipped]}] rule-scopes, [id reason] skipped]
                              (str "rule " scope ":" id " (not loaded: " reason ")"))))
     :rules rules
     :skills (into (sorted-map) (map (fn [[id skill]] [id (:description skill)])) catalog)
     :operations
     (cond-> {"project/instructions"
              {:usage "(project/instructions dir) check nested AGENTS.md before editing under a relative directory, or in an added directory by its absolute path"
               :invoke (fn ([] (scoped workspace dirs ".")) ([dir] (scoped workspace dirs dir)))}}
       (seq rules) (into (rules/operations rules))
       (seq catalog)
       (assoc "skill/load"
              {:usage (skill-usage catalog (reduce + (map :omitted (vals skills))))
               :invoke (partial load-skill catalog shared)}))}))
