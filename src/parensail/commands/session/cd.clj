(ns parensail.commands.session.cd
  (:require [clojure.string :as str]))

(def command
  {:repl? true :rest 0 :args "DIR" :required? true :lane :idle
   :help "Change directory, keeping this chat but not REPL bindings or grants"
   :suggest (fn [{:keys [directories]} part]
              (when directories
                (let [pos (inc (.lastIndexOf ^String part "/"))
                      prefix (subs part 0 pos)
                      partial (str/lower-case (subs part pos))
                      inside (directories prefix)]
                  (take 100 (concat
                             ;; A directory that is typed in full is a choice before those in it.
                             (when (and (seq inside) (= part prefix) (not= "" part)) [[part nil {:directory? true}]])
                             (for [name inside
                                   :when (and (or (not (str/starts-with? name ".")) (str/starts-with? partial "."))
                                              (str/starts-with? (str/lower-case name) partial))]
                               [(str prefix name "/") nil {:directory? true}]))))))
   :run (fn [{:keys [change-directory!]} path] (change-directory! path) nil)})
