(ns parensail.commands.context.memory
  (:require [clojure.string :as str]
            [parensail.client :as client]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(defn- entry [{:keys [id text scope always sources stale]}]
  (str id "  " text
       (when (or always (= :global scope))
         (str "\n    " (str/join " · " (remove nil? [(when (= :global scope) "every project") (when always "always given")]))))
       (when (seq sources) (str "\n    from " (str/join ", " sources)))
       (when (seq stale) (str "\n    changed since: " (str/join ", " stale)))))

(def command
  {:args "[forget ID]" :help "Show what Parensail remembers for this project, or remove one fact" :lane :inspect
   :suggest (fn [_ part] (commands/matching part ["forget"]))
   :run (fn [{:keys [ui say registry]} arg]
          (let [[_ id] (re-matches #"forget\s+(\S+)" (or arg ""))]
            (cond
              id (do (client/forget-memory! id) (say (str "Removed " id ".")))
              arg (say (commands/help registry "memory"))
              :else (let [facts (client/memories)]
                      (if (seq facts)
                        (term/browse! ui (str "Memory · " (count facts)) (str/join "\n\n" (map entry facts)))
                        (say "Nothing saved yet. Ask me to remember something, or I save what took effort to find."))))))})
