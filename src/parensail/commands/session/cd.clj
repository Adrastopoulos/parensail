(ns parensail.commands.session.cd
  (:require [clojure.string :as str]))

(def command
  {:repl? true :args "dir" :required? true :lane :idle
   :help "Change directory, keeping this chat but not REPL bindings or grants"
   :suggest (fn [{:keys [directories]} part]
              (when directories
                (let [pos (inc (.lastIndexOf ^String part "/"))
                      prefix (subs part 0 pos)
                      partial (str/lower-case (subs part pos))]
                  (take 100 (for [name (directories prefix)
                                  :when (and (or (not (str/starts-with? name ".")) (str/starts-with? partial "."))
                                             (str/starts-with? (str/lower-case name) partial))]
                              [(str prefix name "/") nil {:directory? true}])))))
   :run (fn [{:keys [change-directory!]} path] (change-directory! path) nil)})
