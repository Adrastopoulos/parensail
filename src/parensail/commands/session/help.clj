(ns parensail.commands.session.help
  (:require [parensail.commands :as commands]
            [parensail.manual :as manual]
            [parensail.ui.terminal :as term]))

(def command
  {:repl? true :args "[\"topic\"|\"name\"]" :help "List the functions that control Parensail and the pages of the manual, or show one"
   :suggest (fn [{:keys [registry]} part] (commands/matching part (distinct (concat manual/topics (keys registry)))))
   :run (fn ([{:keys [registry]}] (str (commands/help registry) "\n\n" (manual/index)))
          ([{:keys [registry]} topic]
           ;; Some functions have the name of the page that explains them.
           (or (some-> (manual/page topic) (str (when (registry topic) (str "\n`" (commands/help registry topic) "`\n"))))
               (commands/help registry topic))))
   :show (fn [{:keys [ui]} text] (if (commands/page? text) (term/answer! ui text) (term/prose! ui text)))})
