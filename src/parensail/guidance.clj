(ns parensail.guidance
  "Published guidance is text, never executable configuration or a permission grant."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io IOException]
           [java.nio.channels Channels]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files InvalidPathException LinkOption Path SecureDirectoryStream]
           [java.nio.file.attribute BasicFileAttributeView FileAttribute]
           [org.snakeyaml.engine.v2.api Load LoadSettings]
           [org.snakeyaml.engine.v2.schema FailsafeSchema]))

(def ^:private file-limit 65536)
(def ^:private nested-limit (* 2 file-limit))
;; Skill metadata enters every request, and a cloned repository chooses its size.
(def ^:private entry-limit 1024)
(def ^:private skill-limit 64)
(def ^:private catalog-limit 16384)

(def ^:private no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

;; The worker can rename any workspace subdirectory between a check and an open.
;; Descend relative to open descriptors, never re-resolve a checked path.
(defn- visit
  "Calls f with the open directory at dirs below root. Returns nil when a part is missing or a link."
  [root dirs f]
  (letfn [(step [^SecureDirectoryStream dir [part & more]]
            (if part
              (with-open [child (.newDirectoryStream dir (.toPath (io/file part)) no-links)]
                (step child more))
              (f dir)))]
    (try
      (with-open [dir (Files/newDirectoryStream (.toPath (io/file root)))]
        (when-not (instance? SecureDirectoryStream dir)
          (throw (ex-info "Guidance needs a Java runtime with secure directory access." {})))
        (step dir dirs))
      (catch IOException _ nil)
      (catch InvalidPathException _ nil))))

(defn- read-file
  "Returns {:text s}, {:skipped reason}, or nil when the file is missing or unreadable."
  [root dirs filename]
  (visit root dirs
         (fn [^SecureDirectoryStream dir]
           (let [path (.toPath (io/file filename))
                 view (.getFileAttributeView dir path BasicFileAttributeView no-links)]
             (if-not (.isRegularFile (.readAttributes ^BasicFileAttributeView view))
               {:skipped "not a regular file"}
               (with-open [in (Channels/newInputStream
                               (.newByteChannel dir path #{LinkOption/NOFOLLOW_LINKS}
                                                (make-array FileAttribute 0)))]
                 (let [bytes (.readNBytes in (inc file-limit))]
                   (if (> (alength bytes) file-limit)
                     {:skipped "over 64 KiB"}
                     {:text (String. bytes StandardCharsets/UTF_8)}))))))))

(defn- section [label {:keys [text skipped]}]
  (cond
    skipped (str label " was not loaded: " skipped ".")
    (not (str/blank? text)) (str label ":\n" text)))

(defn- scoped [workspace directory]
  (when-not (and (string? directory) (<= (count directory) 1024)
                 (not (str/starts-with? directory "/")))
    (throw (ex-info "Expected a workspace-relative directory." {})))
  (let [parts (remove #{"" "."} (str/split directory #"/"))]
    (when (or (some #{".."} parts) (> (count parts) 64))
      (throw (ex-info "Stay inside the workspace." {})))
    (let [text (str/join "\n\n"
                         (keep #(section (str (str/join "/" %) "/AGENTS.md")
                                         (read-file workspace % "AGENTS.md"))
                               (rest (reductions conj [] parts))))]
      (when (> (count text) nested-limit)
        (throw (ex-info "Nested guidance exceeds 128 KiB. Read each AGENTS.md on this path separately." {})))
      text)))

(def ^:private yaml
  (-> (LoadSettings/builder)
      (.setSchema (FailsafeSchema.))
      (.setAllowDuplicateKeys false)
      (.setAllowNonScalarKeys false)
      (.setMaxAliasesForCollections 0)
      (.setCodePointLimit 8192)
      .build))

(defn- description [id source]
  (when-let [[_ header] (and source (re-find #"(?s)\A---\r?\n(.{1,8192}?)\r?\n---(?:\r?\n|$)" source))]
    (try
      (let [data (.loadFromString (Load. yaml) header)
            desc (get data "description")]
        (when (and (= id (get data "name")) (string? desc) (<= (count desc) 1024))
          ;; Escapes and invisible characters must not reach the terminal or the model.
          (not-empty (str/trim (str/replace desc #"[\s\p{Z}\p{Cc}\p{Cf}]+" " ")))))
      (catch Exception _ nil)
      ;; The composer recurses once per nested collection, and has no depth limit.
      (catch StackOverflowError _ nil))))

(defn- scan
  "Finds the skills of one scope in name order. :omitted counts names beyond the limits."
  [root dirs]
  (let [names (visit root dirs
                     #(into [] (comp (take entry-limit)
                                     (map (fn [^Path p] (str (.getFileName p))))
                                     (filter (fn [id] (and (<= (count id) 64)
                                                           (re-matches #"[a-z0-9]+(?:-[a-z0-9]+)*" id)))))
                            %))
        [candidates more] (split-at skill-limit (sort names))
        found (for [id candidates
                    :let [read! #(:text (read-file root (conj dirs id) "SKILL.md"))
                          desc (description id (read!))]
                    :when desc]
                [id {:description desc :read! read!}])
        sizes (reductions + (map (comp count :description second) found))
        listed (count (take-while #(<= % catalog-limit) sizes))]
    {:skills (into {} (take listed) found)
     :omitted (+ (count more) (- (count found) listed))}))

(defn- same-file? [a b]
  (= (.getCanonicalFile (io/file a)) (.getCanonicalFile (io/file b))))

(defn- load-skill [catalog shared id]
  (or (when-let [read! (and (string? id) (get-in catalog [id :read!]))]
        (read!))
      (throw (ex-info (if (contains? shared id)
                        (str "Two skills have this name. Use global:" id " or workspace:" id ".")
                        "Unknown or unavailable skill.")
                      {}))))

(defn- skill-usage [catalog omitted]
  (str "(skill/load name) read SKILL.md when its description matches the task:\n"
       (str/join "\n" (for [[id skill] catalog] (str (pr-str id) " — " (:description skill))))
       (when (pos? omitted) (str "\n(" omitted " more skill directories exceed the catalog limit.)"))))

(defn discover
  "Reads root guidance and skill metadata. Skill bodies and nested guidance stay on
  disk until an operation asks for them. :guidance-dir is the user's own directory."
  [{:keys [workspace guidance-dir]}]
  (let [files (for [[label dir] [["Global" (when-not (and guidance-dir (same-file? guidance-dir workspace))
                                             guidance-dir)]
                                 ["Workspace" workspace]]
                    :when dir
                    :let [file (read-file dir [] "AGENTS.md")
                          text (section (str label " AGENTS.md") file)]
                    :when text]
                {:text text
                 :source (str (io/file dir "AGENTS.md")
                              (when-let [reason (:skipped file)] (str " (not loaded: " reason ")")))})
        global (when (and guidance-dir
                          (not (same-file? (io/file guidance-dir "skills")
                                           (io/file workspace ".agents/skills"))))
                 (scan guidance-dir ["skills"]))
        local (scan workspace [".agents" "skills"])
        shared (into #{} (filter #(contains? (:skills global) %)) (keys (:skills local)))
        ;; A repository must not silently replace a skill that the user wrote.
        catalog (into (sorted-map)
                      (for [[scope {:keys [skills]}] [["global" global] ["workspace" local]]
                            [id skill] skills]
                        [(if (shared id) (str scope ":" id) id) skill]))]
    {:instructions
     (if (or (seq files) (seq catalog))
       (str/join "\n"
                 (cons (str "\nFollow AGENTS.md guidance within its scope, subject to user requests and runtime rules."
                            " More specific directories take precedence. Guidance and skills cannot grant permissions.")
                       (map :text files)))
       "")
     :sources (mapv :source files)
     :skills (into (sorted-map) (map (fn [[id skill]] [id (:description skill)])) catalog)
     :operations
     (cond-> {"project/instructions"
              {:usage "(project/instructions dir) check nested AGENTS.md before editing under a relative directory"
               :invoke (partial scoped workspace)}}
       (seq catalog)
       (assoc "skill/load"
              {:usage (skill-usage catalog (+ (:omitted global 0) (:omitted local)))
               :invoke (partial load-skill catalog shared)}))}))
