(ns parensail.commands.session.cd
  (:require [clojure.string :as str]
            [parensail.workspace :as workspace]))

(def command
  {:repl? true :args "DIR" :required? true :lane :idle
   :help "Change directory, keeping this chat but not REPL bindings or grants"
   :suggest (fn [{:keys [directories]} arg]
              (when directories
                (let [pos (inc (.lastIndexOf arg "/"))
                      prefix (subs arg 0 pos)
                      partial (str/lower-case (subs arg pos))]
                  (take 100 (for [name (directories prefix)
                                  :when (and (or (not (str/starts-with? name ".")) (str/starts-with? partial "."))
                                             (str/starts-with? (str/lower-case name) partial))]
                              [(str prefix name "/") nil {:replace-argument? true :directory? true}])))))
   :run (fn [{:keys [settings change-directory! say]} path]
          (if-let [options (workspace/change settings path)]
            (change-directory! options)
            (say "Already in this workspace.")))})
