(ns parensail.agent.guidance-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.config :as config]
            [parensail.agent.guidance :as guidance])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private attrs (make-array FileAttribute 0))

(defn- write! [root path text]
  (let [file (io/file root path)]
    (io/make-parents file)
    (spit file text)))

(defn- link! [root path target]
  (let [file (io/file root path)]
    (io/make-parents file)
    (Files/createSymbolicLink (.toPath file) (.toPath (io/file target)) attrs)))

(defn- delete-tree! [file]
  (when-not (Files/isSymbolicLink (.toPath file))
    (run! delete-tree! (.listFiles file)))
  (io/delete-file file))

(defn- with-dirs [f]
  (let [root (.toFile (Files/createTempDirectory (.toAbsolutePath (.toPath (io/file "."))) "guidance" attrs))
        workspace (io/file root "repo")
        config (io/file root "config")]
    (try
      ;; The checkout of these tests holds the directory. Its own guidance must stay out.
      (run! #(.mkdirs %) [(io/file workspace ".git") config])
      (f workspace config)
      (finally (delete-tree! root)))))

(defn- discover [workspace config]
  (guidance/discover {:workspace (str workspace) :guidance-dir config}))

(defn- invoke [found op & args]
  (apply (get-in found [:operations op :invoke]) args))

(defn- skill
  ([id description] (skill id description "body"))
  ([id description body] (str "---\nname: " id "\ndescription: " description "\n---\n" body)))

(defmacro ^:private refused [re & body]
  `(is (~'thrown-with-msg? clojure.lang.ExceptionInfo ~re ~@body)))

(deftest an-empty-project-adds-no-instructions
  (with-dirs
    (fn [workspace config]
      (doseq [dir [config nil (io/file config "missing")]
              :let [found (discover workspace dir)]]
        (is (= {:instructions "" :sources [] :skills {} :rules {}} (dissoc found :operations)))
        (is (= ["project/instructions"] (keys (:operations found))))))))

(deftest nested-guidance-loads-on-request-from-broad-to-specific
  (with-dirs
    (fn [workspace config]
      (write! config "AGENTS.md" "global convention")
      (write! workspace "AGENTS.md" "local convention")
      (write! workspace "src/AGENTS.md" "nested convention")
      (write! workspace "src/api/AGENTS.md" "specific convention")
      (write! workspace "test/AGENTS.md" "sibling convention")
      (let [{:keys [instructions sources] :as found} (discover workspace config)
            nested (invoke found "project/instructions" "./src//api/not-created-yet")]
        (is (re-find #"(?s)global convention.*local convention" instructions))
        (is (not (re-find #"(nested|specific|sibling) convention" instructions)))
        (is (= [(str (io/file config "AGENTS.md")) (str (io/file workspace "AGENTS.md"))] sources))
        (is (re-find #"(?s)src/AGENTS.md:\nnested.*src/api/AGENTS.md:\nspecific" nested))
        (is (not (re-find #"local|sibling" nested)))
        (is (= "" (invoke found "project/instructions" "docs")))
        (doseq [dir ["\u0000" "\ud800"]]
          (is (= "" (invoke found "project/instructions" dir))))
        (doseq [dir ["../config" "src/../../config" "/etc" nil 1 (str/join "/" (repeat 65 "a"))]]
          (refused #"workspace" (invoke found "project/instructions" dir)))))))

(deftest a-subdirectory-gets-the-guidance-of-its-repository
  (with-dirs
    (fn [workspace config]
      (let [sub (io/file workspace "src/api")]
        (.mkdirs sub)
        (write! (.getParentFile workspace) "AGENTS.md" "outside convention")
        (write! workspace "AGENTS.md" "root convention")
        (write! workspace "src/AGENTS.md" "middle convention")
        (write! workspace "src/api/AGENTS.md" "closest convention")
        (write! workspace "test/AGENTS.md" "sibling convention")
        (let [{:keys [instructions sources]} (discover sub config)]
          (is (re-find #"(?s)root convention.*middle convention.*closest convention" instructions))
          (is (not (re-find #"(outside|sibling) convention" instructions)))
          (is (= (map #(.getCanonicalPath (io/file workspace %)) ["AGENTS.md" "src/AGENTS.md" "src/api/AGENTS.md"])
                 (map #(.getCanonicalPath (io/file %)) sources))))
        (is (= 1 (count (re-seq #"root convention" (:instructions (discover sub workspace))))))
        (doseq [path ["AGENTS.md" "src/AGENTS.md"]]
          (write! workspace path (apply str (repeat 65536 "x"))))
        (write! workspace "src/api/deep/AGENTS.md" "deep convention")
        (is (< (count (:instructions (discover (io/file sub "deep") config))) 1500))
        (delete-tree! (io/file workspace ".git"))
        (.mkdirs (io/file sub ".git"))
        (is (= 1 (count (:sources (discover sub config)))))))))

(deftest a-workspace-that-is-the-config-directory-is-read-once
  (with-dirs
    (fn [workspace _]
      (write! workspace "AGENTS.md" "one convention")
      (write! workspace ".agents/skills/check/SKILL.md" (skill "check" "Checks."))
      (is (= 1 (count (:sources (discover workspace workspace)))))
      (is (= {"check" "Checks."} (:skills (discover workspace (io/file workspace ".agents"))))))))

(deftest links-never-expose-files-outside-the-scope
  (with-dirs
    (fn [workspace config]
      (let [outside (io/file (.getParentFile workspace) "outside")]
        (write! outside "AGENTS.md" "private text")
        (write! outside "linked/SKILL.md" (skill "linked" "private text"))
        (link! workspace "AGENTS.md" (io/file outside "AGENTS.md"))
        (link! workspace "file/AGENTS.md" (io/file outside "AGENTS.md"))
        (link! workspace "dir" outside)
        (link! workspace ".agents/skills/linked" (io/file outside "linked"))
        (write! workspace ".agents/skills/swapped/SKILL.md" (skill "swapped" "Swaps."))
        (let [found (discover workspace config)
              file (io/file workspace ".agents/skills/swapped/SKILL.md")]
          (is (not (str/includes? (pr-str found) "private text")))
          (is (str/includes? (:instructions found) "Workspace AGENTS.md was not loaded"))
          (is (re-find #"not loaded" (first (:sources found))))
          (is (= {"swapped" "Swaps."} (:skills found)))
          (is (not (str/includes? (invoke found "project/instructions" "file") "private text")))
          (is (= "" (invoke found "project/instructions" "dir")))
          (io/delete-file file)
          (link! workspace ".agents/skills/swapped/SKILL.md" (io/file outside "AGENTS.md"))
          (refused #"unavailable" (invoke found "skill/load" "swapped")))
        (delete-tree! (io/file workspace ".agents"))
        (link! workspace ".agents/skills" outside)
        (is (= {} (:skills (discover workspace config))))))))

(deftest project-guidance-and-rules-can-link-to-a-markdown-file-of-the-project
  (with-dirs
    (fn [workspace config]
      (let [outside (io/file (.getParentFile workspace) "outside")]
        (write! outside "private.md" "private text")
        (write! workspace "docs/guide.md" "guide convention")
        (write! workspace "docs/principles.md" "---\nalwaysApply: true\n---\nprinciple convention")
        (write! workspace "secret.env" "private text")
        (link! workspace "AGENTS.md" "docs/guide.md")
        (link! workspace "src/AGENTS.md" "../docs/guide.md")
        (link! workspace ".agents/rules/main.md" "../../docs/principles.md")
        (link! workspace "linked-dir" outside)
        (doseq [[id target] {"climbs" "../../../outside/private.md"
                             "absolute" (.getCanonicalPath (io/file outside "private.md"))
                             "through-dir" "../../linked-dir/private.md"
                             "through-link" "climbs.md"
                             "other-type" "../../secret.env"
                             "itself" "itself.md"
                             "missing" "../../docs/none.md"}]
          (link! workspace (str ".agents/rules/" id ".md") target))
        (let [{:keys [instructions rules sources] :as found} (discover workspace config)]
          (is (re-find #"(?s)guide convention.*principle convention" instructions))
          (is (= ["main"] (keys rules)))
          (is (= 7 (count (filter #(str/includes? % "not a regular file") sources))))
          (is (str/includes? (invoke found "project/instructions" "src") "guide convention"))
          (is (not (str/includes? (pr-str found) "private text"))))))))

(deftest a-link-that-changes-during-a-read-never-leads-out-of-the-project
  (with-dirs
    (fn [workspace config]
      (let [outside (io/file (.getParentFile workspace) "outside")
            docs (io/file workspace "docs")
            parked (io/file workspace "parked")
            done? (atom false)]
        (write! outside "guide.md" "private text")
        (write! workspace "docs/guide.md" "guide convention")
        (link! workspace "AGENTS.md" "docs/guide.md")
        (let [swapping (future
                         (while (not @done?)
                           (.renameTo docs parked)
                           (link! workspace "docs" outside)
                           (io/delete-file docs)
                           (.renameTo parked docs)))]
          (try
            (dotimes [_ 500]
              (is (not (str/includes? (:instructions (discover workspace config)) "private text"))))
            (finally (reset! done? true) @swapping)))))))

(deftest oversize-guidance-is-reported-instead-of-loaded
  (with-dirs
    (fn [workspace config]
      (let [full (apply str (repeat 65536 "x"))]
        (write! config "AGENTS.md" full)
        (write! workspace "AGENTS.md" (str full "x"))
        (doseq [dir ["a" "a/b" "a/b/c"]]
          (write! workspace (str dir "/AGENTS.md") full))
        (let [{:keys [instructions sources] :as found} (discover workspace config)]
          (is (str/includes? instructions full))
          (is (str/includes? instructions "Workspace AGENTS.md was not loaded: over 64 KiB."))
          (is (< (count instructions) 66500))
          (is (= [false true] (map #(str/includes? % "over 64 KiB") sources)))
          (is (str/includes? (invoke found "project/instructions" "a") full))
          (refused #"128 KiB" (invoke found "project/instructions" "a/b/c")))))))

(deftest skill-bodies-load-by-name-and-only-metadata-is-published
  (with-dirs
    (fn [workspace config]
      (let [folded "---\r\nname: check\r\ndescription: >-\r\n  Check the\r\n  build.\r\n---\r\nprivate body"
            ours (skill "deploy" "Ours." "our body")
            theirs (skill "deploy" "Theirs." "their body")]
        (write! workspace ".agents/skills/check/SKILL.md" folded)
        (write! config "skills/deploy/SKILL.md" ours)
        (write! workspace ".agents/skills/deploy/SKILL.md" theirs)
        (write! workspace "skills/stray/SKILL.md" (skill "stray" "Out of scope."))
        (write! config ".agents/skills/stray/SKILL.md" (skill "stray" "Out of scope."))
        (let [{:keys [skills] :as found} (discover workspace config)]
          (is (= [["check" "Check the build."] ["global:deploy" "Ours."] ["workspace:deploy" "Theirs."]]
                 (vec skills)))
          (is (sorted? skills))
          (is (not (re-find #"body|stray" (pr-str found))))
          (is (str/includes? (get-in found [:operations "skill/load" :usage]) "Check the build."))
          (is (= folded (invoke found "skill/load" "check")))
          (is (= ours (invoke found "skill/load" "global:deploy")))
          (is (= theirs (invoke found "skill/load" "workspace:deploy")))
          (refused #"global:deploy or workspace:deploy" (invoke found "skill/load" "deploy"))
          (doseq [id ["missing" "../deploy" nil :check]]
            (refused #"Unknown" (invoke found "skill/load" id))))))))

(deftest malformed-or-hostile-skills-do-not-hide-valid-ones
  (with-dirs
    (fn [workspace config]
      (doseq [[id text] {"good" (skill "good" "\"Clear\\e[2J\\u202Eand\\nbuild.\"")
                         "deep" (skill "deep" (str (apply str (repeat 8000 "["))))
                         "deep-key" (str "---\nname: deep-key\n? " (apply str (repeat 4000 "[")) (apply str (repeat 4000 "]"))
                                         "\n: x\ndescription: Hostile.\n---\n")
                         "alias" "---\nname: alias\na: &a [x]\nb: [*a, *a]\ndescription: Hostile.\n---\n"
                         "cycle" "---\nname: cycle\na: &a [*a]\ndescription: Hostile.\n---\n"
                         "twice" "---\nname: twice\ndescription: One.\ndescription: Two.\n---\n"
                         "tagged" (skill "tagged" "!!java.net.URL [\"http://127.0.0.1\"]")
                         "many" (skill "many" "[a, b]")
                         "list" "---\n- name: list\n---\n"
                         "blank" (skill "blank" "\" \\u200B\"")
                         "long" (skill "long" (apply str (repeat 1025 "x")))
                         "header" (skill "header" (str "Large. #" (apply str (repeat 8192 "x"))))
                         "huge" (skill "huge" "Huge." (apply str (repeat 65536 "x")))
                         "other" (skill "good" "Wrong name.")
                         "plain" "# No metadata"
                         "Bad_Name" (skill "Bad_Name" "Wrong form.")}]
        (write! workspace (str ".agents/skills/" id "/SKILL.md") text))
      (.mkdirs (io/file workspace ".agents/skills/empty"))
      (is (= {"good" "Clear [2J and build."} (:skills (discover workspace config)))))))

(deftest a-large-workspace-catalog-stays-bounded-and-keeps-the-users-skills
  (with-dirs
    (fn [workspace config]
      (write! config "skills/zz-mine/SKILL.md" (skill "zz-mine" "Mine."))
      (doseq [n (range 100) :let [id (format "skill-%03d" n)]]
        (write! workspace (str ".agents/skills/" id "/SKILL.md") (skill id (apply str (repeat 1000 "x")))))
      (let [found (discover workspace config)
            usage (get-in found [:operations "skill/load" :usage])]
        (is (= (conj (mapv #(format "skill-%03d" %) (range 16)) "zz-mine") (keys (:skills found))))
        (is (str/includes? usage "84 more"))
        (is (< (count usage) 18000))))))

(defn- home-settings [workspace global home]
  ;; Substitute a private native config directory before any discovery.
  (assoc (config/settings {} {} {"HOME" (str home)})
         :workspace (str workspace) :guidance-dir global))

(deftest shared-home-skills-have-independent-names-and-lazy-bodies
  (with-dirs
    (fn [workspace global]
      (let [home (io/file (.getParentFile workspace) "home")
            settings (home-settings workspace global home)
            path ".agents/skills/check/SKILL.md"]
        (write! home "AGENTS.md" "Not global guidance.")
        (write! home "nested/.agents/skills/ignored/SKILL.md" (skill "ignored" "Nested."))
        (write! (.getParentFile workspace) ".agents/skills/ignored/SKILL.md" (skill "ignored" "Ancestor."))
        (write! home path (skill "check" "Shared." "private body"))
        (let [found (guidance/discover settings)]
          (is (= {"check" "Shared."} (:skills found)))
          (is (empty? (:sources found)))
          (is (not (str/includes? (pr-str found) "private body")))
          (write! home path (skill "check" "Shared." "updated"))
          (is (str/ends-with? (invoke found "skill/load" "check") "updated")))
        (let [explicit (config/settings {:guidance-dir (str global)} {} {"HOME" (str home)})]
          (is (empty? (:skills (guidance/discover (assoc explicit :workspace (str workspace)))))))
        (write! workspace path (skill "check" "Project."))
        (refused #"user:check or workspace:check"
                 (invoke (guidance/discover settings) "skill/load" "check"))
        (write! global "skills/check/SKILL.md" (skill "check" "Native."))
        (let [found (guidance/discover settings)]
          (is (= {"global:check" "Native." "user:check" "Shared." "workspace:check" "Project."}
                 (:skills found)))
          (refused #"global:check or user:check or workspace:check" (invoke found "skill/load" "check"))
          (doseq [[id desc] (:skills found)]
            (is (str/includes? (invoke found "skill/load" id) desc))))))))

(deftest a-workspace-cannot-hide-personal-rules-or-run-its-regular-expressions
  (with-dirs
    (fn [workspace config]
      (let [home (io/file (.getParentFile workspace) "home")]
        (write! home ".agents/rules/conventions.md" "---\nalwaysApply: true\n---\nPersonal standard.")
        (write! workspace ".agents/rules/conventions.md" "---\ndescription: Read for testing.\n---\nProject standard.")
        (write! workspace ".agents/rules/unsafe.md" "---\ncondition: '.*'\n---\nNo automatic triggers.")
        (write! config "rules/hook.md" "---\ncondition: ['touch', 'write']\n---\nCheck first.")
        (link! workspace ".agents/rules/linked.md" (io/file home ".agents/rules/conventions.md"))
        (let [found (guidance/discover (home-settings workspace config home))]
          (is (str/includes? (:instructions found) "Personal standard."))
          (is (not (str/includes? (:instructions found) "Project standard.")))
          (is (str/includes? (get-in found [:operations "rule/load" :usage]) "Read for testing."))
          (is (= "Project standard." (invoke found "rule/load" "workspace:conventions")))
          (is (= "Personal standard." (invoke found "rule/load" "user:conventions")))
          (refused #"Unknown" (invoke found "rule/load" "linked"))
          (is (nil? (get-in found [:rules "unsafe" :patterns])))
          (is (= 2 (count (get-in found [:rules "hook" :patterns])))))))))

(deftest instructions-of-an-added-directory-stop-at-its-boundary
  (with-dirs
    (fn [workspace config]
      (let [dirs (atom [])
            path (.getCanonicalPath config)
            found (guidance/discover {:workspace workspace :dirs dirs})]
        (write! config ".agents/rules/local.md" "---\nalwaysApply: true\n---\nLocal convention.")
        (write! config "src/AGENTS.md" "Nested direction.")
        (refused #"added" (invoke found "project/instructions" path))
        (swap! dirs conj path)
        (is (re-find #"(?s)Local convention.*Nested direction" (invoke found "project/instructions" (str path "/src"))))
        (refused #"workspace" (invoke found "project/instructions" (str path "/../repo")))
        (refused #"added" (invoke found "project/instructions" (str path "-other")))))))

(deftest linked-scopes-cannot-hide-skills-or-redirect-body-reads
  (with-dirs
    (fn [workspace global]
      (let [root (.getParentFile workspace)
            home (io/file root "home")
            settings (home-settings workspace global home)
            path ".agents/skills/check/SKILL.md"]
        (write! home path (skill "check" "Shared."))
        (link! workspace ".agents" (io/file home ".agents"))
        (is (= {"check" "Shared."} (:skills (guidance/discover settings))))
        (is (= {"check" "Shared."} (:skills (guidance/discover (assoc settings :workspace (str home)
                                                                      :guidance-dir (io/file home ".agents"))))))
        (doseq [part ["" ".agents" ".agents/skills" ".agents/skills/check" path]]
          (let [other (io/file root "other")
                target (io/file home part)]
            (write! other path (skill "check" "Other."))
            (let [found (guidance/discover settings)]
              (delete-tree! target)
              (link! home part (io/file other part))
              (refused #"unavailable" (invoke found "skill/load" "check"))
              (is (empty? (:skills (guidance/discover settings))))
              (is (empty? (:skills (guidance/discover (assoc settings :user-home (io/file home "."))))))
              (io/delete-file target)
              (write! home path (skill "check" "Shared.")))))))))
