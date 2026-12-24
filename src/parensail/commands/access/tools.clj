(ns parensail.commands.access.tools
  (:require [clojure.string :as str]
            [parensail.session :as session]))

(def command
  {:repl? true :help "List available REPL functions"
   :run (fn [{:keys [session say start! busy?]} _]
          (let [{:keys [operations settings state worker]} session
                names (into ["(file/lines path first last) numbered lines, up to 100"
                             "(file/edit path old new) or (file/edit path [[old new] ...])"
                             "(file/write path text) replace or create a file"
                             "(file/changes) or (file/changes path) review this REPL’s helper writes"]
                            (map :usage) (vals operations))
                show! (fn [helpers] (say (str/join "\n" (cond-> names helpers (conj helpers)))))]
            (if (and (not busy?) (:init settings) (not @worker))
              (start! #(show! (session/helpers! session)))
              (show! (:helpers @state)))))})
