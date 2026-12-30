(ns parensail.runtime
  "Identity of the running application, read once when this namespace loads.
  A later edit or installation describes the next process, not this one."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io])
  (:import [clojure.lang RT]
           [java.io File]
           [java.net URL]))

(defn identify
  "Describes the application that a class loader provides. Only install.sh writes
  build.edn, and only into the JAR."
  [loader]
  (let [^URL source (io/resource "parensail/runtime.clj" loader)
        build (io/resource "parensail/build.edn" loader)]
    (cond
      (and source (= "file" (.getProtocol source)))
      ;; A checkout can have uncommitted edits, so its commit does not identify this code.
      {:mode :source :revision nil
       :directory (-> (io/file source) .getCanonicalFile .getParentFile .getParentFile)}
      build (assoc (edn/read-string (slurp build)) :mode :installed)
      :else {:mode :unknown :revision nil})))

(def ^:private application (identify (RT/baseLoader)))

(defn info
  "Returns :mode (:installed, :source or :unknown) and :revision, which is nil when
  unknown. The revision of an installation with uncommitted changes ends in -dirty.
  An installation also has :built-at."
  []
  (dissoc application :directory))

(defn- shares-source? [^File directory workspace]
  (let [source (.toPath directory)
        root (.toPath (.getCanonicalFile (io/file workspace)))]
    (or (.startsWith source root) (.startsWith root source))))

(defn describe
  "Explains which code runs and how to run other code. The model can send this to a
  provider, so it relates a source checkout to the workspace and never names its path."
  ([context] (describe application context))
  ([{:keys [mode revision directory] :as application} {:keys [workspace reload? head]}]
   (let [local? (boolean (and directory (shares-source? directory workspace)))
         base (some-> revision (.split "-" 2) first)
         match (cond (not (and head base)) :unknown (= base head) :same-head :else :different)
         restart (if reload? "(app/reload)" "a restart")]
     (assoc (dissoc application :directory)
            :revision (or revision "unknown") :workspace-head head :comparison match
            :workspace-source? local?
            :code (cond
                    (= mode :installed)
                    (str "The installed JAR does not load edits in this directory. "
                         (case match
                           :different "The local HEAD differs from the build commit. This does not establish which is newer."
                           :same-head "Local HEAD matches the build commit. Uncommitted files may differ."
                           "The checkout has not been matched to this build."))
                    local? "Source from this workspace is running, as it was at launch. Later edits need a restart."
                    (= mode :source) "Source from a checkout outside this workspace is running. It does not load workspace edits."
                    :else "The packaging is unknown. Do not assume that workspace edits are loaded.")
            :checks (str "Use project/run for ordinary checks. Sandboxes cannot nest: tests that launch a sandbox"
                         " need a separate host run, never an automatic retry.")
            :reload? (boolean reload?)
            :reload (if reload?
                      "(app/reload) loads the installed release into this process. The conversation, REPL, grants and jobs stay. A release with other libraries or another JDK restarts the app instead."
                      "(app/reload) is unavailable. It needs the interactive terminal launcher and a saved conversation.")
            :update (case mode
                      :installed (str (when (not= match :same-head)
                                        "Don't install or assume resume support from unverified code. Check the checkout first. ")
                                      "Test trusted, current source with ./bin/parensail, without replacing the installed app. "
                                      "Exit first, then add resume ID to resume the conversation here. "
                                      restart " alone reloads the installed app, not the source.")
                      :source (str "Review changes before " restart ": the source is run on the host. "
                                   "No installation needed. Only the running checkout is reloaded.")
                      "On the host: ./bin/parensail in a Parensail checkout runs its source.")))))
