(ns parensail.commands.access.logout
  (:require [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :args "server" :required? true :help "Remove the stored sign-in of an MCP server"
   :run (fn [_ server] (client/logout! server) server)
   :show (fn [{:keys [ui]} server] (term/note! ui (str "Removed the sign-in for " server ".")))})
