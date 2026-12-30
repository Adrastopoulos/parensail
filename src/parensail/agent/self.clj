(ns parensail.agent.self
  "How a session inspects and changes the application that runs it."
  (:require [parensail.workspace.host :as host]
            [parensail.image :as image]
            [parensail.agent.introspection :as introspection]))

(defn- full-name [name]
  ;; "app/words" names the command that parensail.commands.<section>.words defines.
  (if-let [[_ id] (and (string? name) (re-matches #"app/([a-z][a-z0-9-]*)" name))]
    (re-pattern (str "parensail\\.commands\\.[a-z0-9-]+\\." id "/command"))
    name))

(defn- live-definition [live name]
  (let [wanted (full-name name)]
    (if (instance? java.util.regex.Pattern wanted)
      (some #(when (re-matches wanted %) (image/definition live %)) (:definitions (image/status live)))
      (image/definition live wanted))))

(defn- source [live released]
  (fn self-source
    ([name] (self-source name 0))
    ([name offset]
     (if-let [{:keys [name source]} (live-definition live name)]
       (introspection/source-page {:name name :kind "live" :source source} offset)
       (released name offset)))))

(defn operations [functions live approve]
  (let [inspection (introspection/operations functions)]
    (if-not live
      inspection
      (-> inspection
          (update-in ["self/source" :invoke] (partial source live))
          (assoc
           "self/status"
           {:usage "(self/status) live definitions of this session, undo steps and what is saved"
            :invoke #(image/status live)}
           "self/redefine!"
           {:usage (str "(self/redefine! \"parensail.agent.loop/step\" \"(defn step [session state] ...)\") replaces any function of the"
                        " agent loop, commands or terminal while they run. Start from (self/source name). The next call uses it."
                        " \"parensail.commands.live.NAME/command\" adds the function (NAME) to this REPL and the command /NAME for the user, as a map of :help and"
                        " :run (fn [context & args] data); \"parensail.live.NS/f\" adds a helper."
                        " A spare copy must pass a test turn first. A change that breaks a turn is rolled back.")
            :invoke (partial image/redefine! live)}
           "self/eval"
           {:usage (str "(self/eval \"code\") evaluates code inside the running application, as text, to look at its state or try a function."
                        " Use self/redefine! for changes that must survive a restart.")
            :invoke (partial image/evaluate! live)}
           "self/undo!"
           {:usage "(self/undo!) returns to the definitions before the last change"
            :invoke #(image/rollback! live)}
           "self/save!"
           {:usage "(self/save!) asks the user to keep the live definitions for all later sessions"
            :invoke #(image/save! live (partial host/approve! approve))})))))
