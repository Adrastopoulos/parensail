(ns parensail.commands.access.tools
  (:require [clojure.string :as str]
            [parensail.session :as session]))

(def command
  {:repl? true :help "List available REPL functions"
   :run (fn [{:keys [session say start! busy?]} _]
          (let [{:keys [settings state worker]} session
                names (mapv :usage (vals (session/functions session)))
                show! (fn [helpers] (say (str/join "\n" (cond-> names helpers (conj helpers)))))]
            (if (and (not busy?) (:init settings) (not @worker))
              (start! #(show! (session/helpers! session)))
              (show! (:helpers @state)))))})
