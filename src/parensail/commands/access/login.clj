(ns parensail.commands.access.login
  (:require [clojure.string :as str]
            [parensail.client :as client]
            [parensail.commands :as commands]))

(def ^:private states
  {:signed-in "signed in" :needed "needs a sign-in" :optional "not signed in, but some tools can need it"
   :none "no sign-in needed" :unreachable "no answer"})

(def command
  {:repl? true :args "[NAME [off]]" :lane :serial
   :help "Show the sign-ins of your MCP servers, sign in through the browser, or remove a sign-in"
   :run (fn [{:keys [say registry]} arg]
          (let [[server off & more] (when-not (str/blank? arg) (str/split (str/trim arg) #"\s+"))]
            (cond
              (or more (not (contains? #{nil "off"} off))) (say (commands/help registry "login"))
              off (do (client/logout! server) (say (str "Removed the sign-in for " server ".")))
              server (do (client/login! server) (say (str "Signed in to " server ".")))
              :else (let [logins (client/logins)
                          width (reduce max 0 (map (comp count :server) logins))]
                      (say (if (seq logins)
                             (str/join "\n" (for [{:keys [server state]} logins]
                                              (format (str "%-" width "s  %s") server (states state))))
                             "No MCP servers over HTTP are configured."))))))})
