(ns parensail.commands.access.mcp
  (:require [parensail.commands.access.login :as login]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :help "List the MCP servers of your settings with their sign-in. (login \"server\") signs in"
   :run (fn [_] (vec (client/call! :mcp-servers)))
   :show (fn [{:keys [ui]} servers]
           (term/message! ui (if (seq servers) (login/text servers) "No MCP server is configured. (help \"settings\") explains the entry :mcp.")))})
