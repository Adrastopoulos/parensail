(ns parensail.commands.repl.live
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(defn- summary [{:keys [definitions saved? undo evaluated? skipped note problem]}]
  (str/join "\n" (remove nil? [(if (seq definitions)
                                 (str "Changed live: " (str/join ", " definitions) (when-not saved? " · not saved"))
                                 "Running the release without live changes.")
                               (when evaluated? "The running process also holds other evaluated code. (live :reset) removes it.")
                               (when (pos? undo) (str "(live :undo) returns to the previous version (" undo ")."))
                               (when (seq skipped)
                                 (str "Skipped, because the release changed below them: " (str/join ", " skipped)))
                               note problem])))

(def command
  ;; Changes need an idle session: a queued save could otherwise store a
  ;; definition that the agent adds after the person asked.
  {:args "[:save|:undo|:reset]" :repl? true :lane :setting-idle
   :help "Show, keep or undo changes to the running application"
   :suggest (fn [_ part] (commands/matching part [:save :undo :reset]))
   :run (fn ([_] (client/live! nil))
          ([_ action]
           (when-not (#{"save" "undo" "reset"} action) (throw (ex-info "Use (live :save), (live :undo) or (live :reset)." {})))
           (client/live! (keyword action))))
   :show (fn [{:keys [ui]} status] (term/message! ui (summary status)))})
