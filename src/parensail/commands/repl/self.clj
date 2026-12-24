(ns parensail.commands.repl.self
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def command
  {:args "[doc|source|references] [NAME] [OFFSET]" :repl? true :lane :inspect
   :help "Inspect the running app, e.g. /self source /resume or /self doc session/history"
   :suggest (fn [_ part] (commands/matching part ["doc" "source" "references"]))
   :run (fn [{{:keys [operations]} :session :keys [ui]} arg]
          (let [[mode name offset] (when arg (str/split arg #"\s+" 3))
                [mode name] (if (#{"source" "references" "doc"} mode) [mode name] ["doc" mode])
                call (get-in operations [(str "self/" mode) :invoke])
                result (cond offset (call name (parse-long offset)) name (call name) (= mode "doc") (call)
                             :else (throw (ex-info "Supply the name of a command or function." {})))
                text (cond
                       (:source result) (:source result)
                       (:references result) (str/join "\n" (cons (:analysis result)
                                                                 (for [{:keys [path line text]} (:references result)]
                                                                   (str path ":" line "  " text))))
                       (or (:definitions result) (:namespaces result))
                       (str/join "\n" (map :name (or (:definitions result) (:namespaces result))))
                       :else (str/join "\n" (remove nil? [(:usage result) (:help result) (:doc result)
                                                          (when-let [args (:arglists result)] (str/join " " args))
                                                          (some-> (:examples result) pr-str)])))]
            (term/browse! ui (str (:name result) (when-let [path (:path result)] (str " · " path ":" (:line result))))
                          (str text (when-let [n (:next result)] (str "\n/self " mode " " (or name "parensail") " " n))))))})
