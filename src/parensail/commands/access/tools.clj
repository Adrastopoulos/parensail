(ns parensail.commands.access.tools
  (:require [clojure.string :as str]
            [parensail.client :as client]))

(def command
  {:repl? true :help "List available REPL functions"
   :run (fn [{:keys [session say start! busy?]} _]
          (let [{:keys [settings state worker?]} session
                names (mapv :usage (vals (client/functions session)))
                show! (fn [helpers] (say (str/join "\n" (cond-> names helpers (conj helpers)))))]
            (if (and (not busy?) (:init? settings) (not worker?))
              (start! #(show! (client/helpers!)))
              (show! (:helpers @state)))))})
