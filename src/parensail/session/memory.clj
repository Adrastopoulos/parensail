(ns parensail.session.memory
  "Facts that later sessions can use. Stores keep them, and this namespace gives
  the model and the person one view of all stores.

  A store is a map of functions. A fact is a map with :id, :text and :sources.
  :find     words and a limit: the facts that match, best first
  :list     a limit: its facts, newest first
  :save     a fact without :id: keeps it
  :correct  an ID and a fact: puts the fact in the place of the old one
  :forget   an ID: removes the fact

  The files on this computer are the store that is always there."
  (:require [clojure.string :as str]
            [parensail.session.memory.files :as files]))

(def ^:private text-limit 2000)
(def ^:private source-limit 8)
(def ^:private find-limit 10)

(defn- fail! [text] (throw (ex-info text {})))

(defn open
  "project identifies the repository, so that its worktrees share their facts."
  ([settings project] (open settings project nil))
  ([settings project messages] (files/open settings project messages)))

(def recall! files/recall!)

(defn all
  "Every fact, for the person."
  [memory]
  (vec ((:list (files/store memory nil)) nil)))

(defn- check-fact! [{:keys [text sources]}]
  (when (or (str/blank? text) (> (count text) text-limit))
    (fail! (str "Give one fact as text, up to " text-limit " characters.")))
  (when-not (and (or (nil? sources) (vector? sources)) (<= (count sources) source-limit))
    (fail! (str "Give :sources as a vector of up to " source-limit " paths, URLs or quotes.")))
  (when-not (every? #(and (string? %) (not (str/blank? %)) (<= (count %) 1000)) sources)
    (fail! "Give each source as a path, URL or short quote.")))

(defn save! [memory session-id text {:strs [sources scope always replaces]}]
  (let [fact {:text (when (string? text) (str/trim text)) :sources sources :scope scope :always always}
        {:keys [save correct]} (files/store memory session-id)]
    (check-fact! fact)
    (when-not (contains? #{nil "project" "global"} scope) (fail! "Use \"project\" or \"global\" for :scope."))
    (if replaces (correct replaces fact) (save fact))))

(defn forget!
  "Removes a fact. If the agent was given it, its next prompt says so."
  [memory id]
  ((:forget (files/store memory nil)) id))

(defn find-facts [memory words]
  (when-not (and (string? words) (not (str/blank? words))) (fail! "Give words to search for."))
  (vec ((:find (files/store memory nil)) words find-limit)))

(defn operations [memory session-id]
  {"memory/find" {:usage "(memory/find \"words\") facts saved in this project or for all projects, with :stale sources"
                  :invoke (partial find-facts memory)}
   "memory/save" {:usage (str "(memory/save \"One fact.\" {:sources [\"src/a.clj\" \"https://…\" \"the user's words\"]}) for later sessions."
                              " Options: :scope \"global\" for every project, :always true for a standing preference, :replaces id to correct one."
                              " Never save credentials or progress notes.")
                  :invoke (fn ([text] (save! memory session-id text {})) ([text options] (save! memory session-id text options)))}
   "memory/forget" {:usage "(memory/forget id) removes a fact that is wrong or no longer needed"
                    :invoke (fn [id]
                              (let [result (forget! memory id)]
                                (swap! (:given memory) dissoc id)
                                result))}})
