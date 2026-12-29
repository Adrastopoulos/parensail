(ns parensail.commands.context.memory
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(defn- entry [{:keys [id text scope always sources stale]}]
  (str id "  " text
       (when (or always (= "global" scope))
         (str "\n    " (str/join " · " (remove nil? [(when (= "global" scope) "every project") (when always "always given")]))))
       (when (seq sources) (str "\n    from " (str/join ", " sources)))
       (when (seq stale) (str "\n    changed since: " (str/join ", " stale)))))

(def command
  {:help "Show what Parensail remembers for this project. (forget \"id\") removes one fact"
   :run (fn [_] (vec (client/memories)))
   :show (fn [{:keys [ui]} facts]
           (if (seq facts)
             (term/browse! ui (str "Memory · " (count facts)) (str/join "\n\n" (map entry facts)))
             (term/message! ui "Nothing saved yet. Ask me to remember something, or I save what took effort to find.")))})
