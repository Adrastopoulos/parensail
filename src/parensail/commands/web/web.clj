(ns parensail.commands.web.web
  (:require [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(def command
  {:args "[:on|:ask|:off]" :help "Allow agent search queries, ask per query, or switch search off"
   :suggest (fn [_ part] (commands/matching part [:on :ask :off]))
   :run (fn [{:keys [session]} & [scope]]
          (when-not (:search? session)
            (throw (ex-info "Search is unavailable. Name a search server at :web in the settings, as parensail --help shows, and do not use read-only mode." {})))
          (when scope (client/permit-search! (keyword scope)))
          (:search @(:policy @client/current)))
   :show (fn [{:keys [ui]} scope] (term/note! ui (str "Agent web search: " scope " · page reads require approval")))})
