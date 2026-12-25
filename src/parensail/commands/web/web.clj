(ns parensail.commands.web.web
  (:require [parensail.client :as client]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def command
  {:args "[on|ask|off]" :help "Allow agent search queries, ask per query, or switch search off"
   :suggest (fn [_ part] (commands/matching part ["on" "ask" "off"]))
   :run (fn [{:keys [ui session]} scope]
          (if-not (:search! session)
            (term/note! ui "Search is unavailable. Enable :web in trusted settings outside read-only mode.")
            (do (when scope (client/permit-search! (keyword scope)))
                (term/note! ui (str "Agent web search: " (name (:search @(:policy @client/current)))
                                    " · page reads require approval")))))})
