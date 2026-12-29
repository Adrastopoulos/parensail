;; An example for :policy-file. It judges a command by the programs that it would run,
;; so a search for a word is not taken for the command of that name. It needs
;; programs.clj beside it. The last value of the file is the policy.
(require '[clojure.java.io :as io])
(load-file (str (io/file (.getParentFile (io/file *file*)) "programs.clj")))

(defn refusal [{:keys [program args]}]
  (cond (and (#{"env" "printenv"} program) (empty? args))
        "It prints every variable, also secrets. Read one with printenv NAME."
        (and (= "git" program) (some #{"--no-verify"} args))
        "Repair what the Git hook complains about."))

(fn [{:keys [argv]}]
  (when argv
    (let [{:keys [programs unclear?]} ((resolve 'programs/of-argv) argv)]
      (if unclear?
        "This line hides a program, for example behind a variable. Write its name into the line."
        (some refusal programs)))))
