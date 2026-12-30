(ns parensail.commands.work.shell
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  {:args "\"command\"" :required? true
   :help "Run a shell command outside the sandbox. Only a line you type can do this"
   :run (fn [_ line] (client/shell! line))
   :show (fn [{:keys [ui bench]} {:keys [exit out]}]
           (when-not (str/blank? out) (term/message! ui (str/trimr out)))
           (when-not (zero? exit) (term/note! ui (str "exit " exit)))
           ((:workspace! bench)))})
