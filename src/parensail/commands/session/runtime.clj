(ns parensail.commands.session.runtime
  (:require [clojure.string :as str]
            [parensail.session :as session]
            [parensail.terminal :as term]))

(def command
  {:repl? true :lane :inspect :help "Compare the running build with local HEAD and show how to reload"
   :run (fn [{:keys [ui session]} _]
          (let [{:keys [mode revision built-at workspace-head code reload update live]} (session/runtime-info session)]
            (term/prose! ui (str/join "\n" [(str "Launch: " (name mode) " · revision: " revision
                                                 (when built-at (str " · built: " built-at))
                                                 (when workspace-head (str "\nLocal HEAD: " workspace-head)))
                                            code reload update
                                            (if (:enabled live)
                                              (str "Live development on · " (count (:active live)) " definitions · /live")
                                              "Live development off · start with --dev for reversible definitions.")]))))})
