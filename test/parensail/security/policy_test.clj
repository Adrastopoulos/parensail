(ns parensail.security.policy-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.config :as config]
            [parensail.security.permissions :as permissions]
            [parensail.security.policy :as policy]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-policy [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "policy" (make-array FileAttribute 0))))
        config (io/file root "config.edn")
        file (io/file root "limits.clj")
        dir (doto (io/file root "workspace") .mkdir)
        other (doto (io/file root "private") .mkdir)]
    (try
      (spit config "{:policy-file \"limits.clj\" :commands true}")
      (spit file (str "(require '[clojure.string :as str])\n"
                      "(defn restricted? [part] (str/includes? part \"forbidden\"))\n"
                      "(fn [{:keys [command read write]}]\n"
                      "  (cond (= \"false\" command) (throw (Exception. \"private\"))\n"
                      "        (some true? (for [part (str/split (str command) #\";\")] (restricted? part))) \"Personal command restriction\"\n"
                      "        (= (or write read) " (pr-str (str other)) ") \"Personal directory restriction\"))"))
      (f (assoc (config/read-config (str config)) :workspace (str dir) :event! identity :background? true)
         dir other)
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-refusal-precedes-approval-grants-and-full-access-in-every-command-helper
  (with-policy
    (fn [settings dir other]
      (let [asked (atom [])
            s (session/open-session (assoc settings :allowed-commands [["touch" "forbidden"]]
                                           :approve #(do (swap! asked conj %) true)))
            cell #(session/evaluate! s %)]
        (try
          (doseq [mode [:workspace :full :auto :ask]]
            (permissions/change! (:policy s) mode)
            (doseq [code ["(sh \"touch forbidden\")" "(sh! \"touch forbidden\")" "(sh/sh \"touch\" (str \"for\" \"bidden\"))"
                          "(project/run \"touch\" \"forbidden\")" "(host/run \"touch\" \"forbidden\")"
                          "(host/run \"printf 1 > forbidden\")" "(job/start \"touch forbidden\")"
                          "(job/start \"touch forbidden\" {:host true})"]]
              (is (str/includes? (cell code) "Personal command restriction") code)))
          (is (not (.exists (io/file dir "forbidden"))))
          (is (str/includes? (cell "(host/run \"false\")") "policy failed"))
          (is (str/includes? (cell (str "(project/add-dir " (pr-str (str other)) ")")) "directory restriction"))
          (is (thrown-with-msg? Exception #"directory restriction" (session/add-read! s (str other))))
          (is (empty? @asked))
          (is (= "0" (cell "(:exit (sh \"touch allowed\"))")))
          (is (.isFile (io/file dir "allowed")))
          (finally ((:close! s))))))))

(deftest a-policy-judges-the-programs-of-a-command-and-not-its-words
  (let [policy (fn [{:keys [programs unclear?]}]
                 (cond unclear? "Write the program into the line."
                       (some (fn [{:keys [program args]}] (or (= "env" program) (= ["git" "stash"] [program (first args)]))) programs)
                       "Read one variable with printenv NAME."))
        refused? #(try (policy/command! policy "." %) false (catch Exception e (ex-message e)))]
    (doseq [line ["rg 'export|env|set' src | head" "git commit -m 'Explain; env and git stash'" "cat <<'E'\nenv\nE"]]
      (is (not (refused? ["/bin/sh" "-c" line])) line))
    (is (not (refused? ["rg" "x; env"])))
    (doseq [line ["cd a && env" "echo $(git stash)" "bash -c 'git stash'" "sudo git stash"]]
      (is (str/includes? (refused? ["/bin/sh" "-c" line]) "printenv NAME") line))
    (is (str/includes? (refused? ["/bin/sh" "-c" "$TOOL stash"]) "Write the program"))))

(deftest the-workspace-cannot-supply-the-host-policy-or-override-a-directory-refusal
  (with-policy
    (fn [settings dir other]
      (spit (io/file dir "limits.clj") "(spit \"ran\" \"bad\") (constantly nil)")
      (doseq [read-only? [true false]]
        (is (thrown-with-msg? Exception #"directory restriction"
                              (session/open-session (assoc settings :workspace (str other) :read-only? read-only?)))))
      (let [s (session/open-session settings)]
        (try
          (is (= "42" (session/evaluate! s "(+ 40 2)")))
          (is (not (.exists (io/file dir "ran"))))
          (is (thrown-with-msg? Exception #"private configuration" (session/add-read! s (str (io/file (.getParentFile dir) "limits.clj")))))
          (finally ((:close! s))))))))

(deftest sign-in-files-cannot-be-opened-through-a-workspace-an-added-directory-or-a-read-grant
  (with-policy
    (fn [settings dir _]
      (let [state (io/file (.getParentFile dir) "sessions")
            credentials (doto (io/file state "credentials") .mkdirs)
            file (io/file credentials "test.edn")
            opts (assoc settings :state-dir state :full true)
            s (session/open-session opts)]
        (try
          (spit file "private")
          (doseq [path [state credentials file]]
            (is (thrown-with-msg? Exception #"sign-ins" (session/add-read! s (str path)))))
          (is (thrown-with-msg? Exception #"sign-ins" (session/open-session (assoc opts :workspace (str credentials)))))
          (is (str/includes? (session/evaluate! s (str "(project/add-dir " (pr-str (str state)) ")")) "sign-ins"))
          (finally ((:close! s))))))))
