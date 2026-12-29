(ns parensail.commands.context.context
  (:require [clojure.string :as str]
            [parensail.session.activity :as activity]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.views :as views]))

(defn- details [{:keys [sources skills state meter]} window]
  (let [{:keys [messages usage context model]} @state
        input (:input usage)
        limit (window model)
        {:keys [reports requests] :as totals} (activity/snapshot meter)]
    (str (count messages) " messages · " (count (filter :tool_call_id messages)) " tool results"
         (when model
           (str "\nWindow: " (or limit "unknown") (when limit " tokens")
                (when-let [pct (ribbon/percent input limit)] (str " · " pct "% used by last input"))))
         (when usage (str "\nLast request (tokens): " (views/token-summary usage)))
         (when reports (str "\nReported tokens (" reports "/" requests " calls): "
                            (views/token-summary totals)))
         (when-let [through (:through context)]
           (str "\nMessages 1 to " through " are sent as " (if (:summary context) "a summary" "short quotes")
                ", the rest word for word"))
         "\nInstructions: " (if (seq sources) (str/join ", " sources) "none")
         "\nSkills: " (if (seq skills) (str/join ", " (keys skills)) "none"))))

(def command
  {:help "Show loaded instructions, message counts and context limits"
   :run (fn [{:keys [session bench]}] (details session (:window bench)))})
