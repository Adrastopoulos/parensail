(ns parensail.commands.context.context
  (:require [clojure.string :as str]
            [parensail.activity :as activity]
            [parensail.context :as context]
            [parensail.ribbon :as ribbon]
            [parensail.terminal :as term]))

(defn- token-summary [counts]
  (str/join " · " (for [[key label] [[:input "input"] [:output "output"]
                                     [:cache-read "cache read"] [:cache-write "cache write"]]
                        :let [n (counts key)] :when n]
                    (str n " " label))))

(defn- details [{:keys [sources skills settings state meter]} window]
  (let [{:keys [messages usage projection model]} @state
        input (:input usage)
        limit (window model)
        {:keys [reports requests] :as totals} (activity/snapshot meter)]
    (str (count messages) " messages · " (count (filter :tool_call_id messages)) " tool results"
         (when model
           (str "\nWindow: " (or limit "unknown") (when limit " tokens")
                (when-let [pct (ribbon/percent input limit)] (str " · " pct "% used by last input"))))
         (when usage (str "\nLast request (tokens): " (token-summary usage)))
         (when reports (str "\nReported tokens (" reports "/" requests " calls): " (token-summary totals)))
         "\nTool history: " (when projection (str (:kept-tool-chars projection) " / "))
         (or (:tool-budget projection) (context/tool-budget (:tool-history-chars settings) limit)) " characters"
         (when projection (str " · " (:kept-rounds projection) " rounds kept · " (:omitted-rounds projection) " omitted"))
         "\nAnswers: " (when projection (str (:kept-answer-chars projection) " characters kept · "
                                             (:omitted-answers projection) " omitted · "))
         (or (:answer-history-chars settings) context/default-answer-budget) " plus latest"
         "\nInstructions: " (if (seq sources) (str/join ", " sources) "none")
         "\nSkills: " (if (seq skills) (str/join ", " (keys skills)) "none"))))

(def command
  {:help "Show loaded instructions, message counts and context limits"
   :run (fn [{:keys [ui session bench]} _] (term/prose! ui (details session (:window bench))))})
