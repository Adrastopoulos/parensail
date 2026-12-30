(ns parensail.commands.access.tools
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :help "List the functions that the agent can use in the REPL"
   :run (fn [{:keys [session busy?]}]
          (let [{:keys [settings state worker?]} session
                helpers (if (and (not busy?) (:init? settings) (not worker?)) (client/call! :helpers) (:helpers @state))]
            (cond-> (mapv :usage (vals (:operations session))) helpers (conj helpers))))
   :show (fn [{:keys [ui]} usages] (term/message! ui (str/join "\n" usages)))})
