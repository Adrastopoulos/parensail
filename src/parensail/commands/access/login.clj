(ns parensail.commands.access.login
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def ^:private states
  {"program" "a program on this computer" "signed-in" "signed in" "needed" "needs a sign-in" "optional" "not signed in, but some tools can need it"
   "none" "no sign-in needed" "unreachable" "no answer"})

(defn text
  "The states of servers and services, one in each line."
  [logins]
  (let [width (reduce max 1 (map (comp count :server) logins))]
    (str/join "\n" (for [{:keys [server state]} logins] (format (str "%-" width "s  %s") server (states state))))))

(def command
  {:repl? true :args "[server]"
   :help "List the sign-ins of your MCP servers and model services, or sign in to one through the browser"
   :run (fn ([_] (vec (client/call! :logins)))
          ([_ server] (client/call! :login server) [{:server server :state :signed-in}]))
   :show (fn [{:keys [ui]} logins]
           (term/message! ui (if (seq logins) (text logins) "No MCP server over HTTP and no model service with a sign-in is configured.")))})
