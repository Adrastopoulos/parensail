(ns parensail.commands.context.memory
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(defn- place [scope]
  (case scope "project" "this project" "global" "every project" (str "store " scope)))

(defn- entry [{:keys [id text scope always sources stale problem]}]
  (or problem
      (str id "  " text
           "\n    " (place scope) (when always " · always given")
           (when (seq sources) (str "\n    from " (str/join ", " sources)))
           (when (seq stale) (str "\n    changed since: " (str/join ", " stale))))))

(def command
  {:help "Show what Parensail remembers for this project. (forget \"id\") removes one fact"
   :run (fn [_] (vec (client/call! :memories)))
   :show (fn [{:keys [ui]} facts]
           (if (seq facts)
             (term/browse! ui (str "Memory · " (count (remove :problem facts))) (str/join "\n\n" (map entry facts)))
             (term/message! ui "Nothing saved yet. Ask me to remember something, or I save what took effort to find.")))})
