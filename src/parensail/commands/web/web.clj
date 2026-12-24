(ns parensail.commands.web.web
  (:require [parensail.commands :as commands]
            [parensail.interaction :as interaction]
            [parensail.permissions :as permissions]
            [parensail.terminal :as term]))

(def command
  {:args "[on|ask|off]" :help "Allow agent search queries, ask per query, or switch search off"
   :suggest (fn [_ part] (commands/matching part ["on" "ask" "off"]))
   :run (fn [{:keys [ui session pending]} scope]
          (if-not (:search! session)
            (term/note! ui "Search is unavailable. Enable :web in trusted settings outside read-only mode.")
            (let [policy (:policy session)]
              (when scope
                (permissions/search! policy (keyword scope))
                (let [{:keys [action token]} @pending]
                  (when (:search action)
                    (case scope
                      "on" (interaction/decide! pending token true)
                      "off" (interaction/decide! pending token :skip)
                      nil))))
              (term/note! ui (str "Agent web search: " (name (:search @policy)) " · page reads require approval")))))})
