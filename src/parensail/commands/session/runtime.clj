(ns parensail.commands.session.runtime
  (:require [clojure.string :as str]
            [parensail.client :as client]
            [parensail.terminal :as term]))

(def command
  {:repl? true :lane :inspect :help "Compare the running build with local HEAD and show how to reload"
   :run (fn [{:keys [ui]} _]
          (let [{:keys [mode revision built-at workspace-head code reload update live]} (client/runtime-info)]
            (term/prose! ui (str/join "\n" [(str "Launch: " (name mode) " · revision: " revision
                                                 (when built-at (str " · built: " built-at))
                                                 (when workspace-head (str "\nLocal HEAD: " workspace-head)))
                                            code reload update
                                            (when live
                                              (str "Live changes: " (count (:definitions live)) " · /live"))]))))})
