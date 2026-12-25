(ns parensail.commands.access.permissions
  (:require [clojure.string :as str]
            [parensail.client :as client]
            [parensail.commands :as commands]))

(defn summary [{:keys [policy paths settings search!]}]
  (let [{:keys [mode grants commands search]} @policy
        tools (:executables settings)]
    (str "Mode: " (name mode) " · host grants: " (+ (count grants) (count commands))
         (when search! (str " · web search: " (name search)))
         (when (seq tools) (str "\nExecutables: " (str/join ", " tools)))
         (when (seq @paths) (str "\nRead-only: " (str/join ", " @paths))))))

(def command
  {:repl? true :args "[workspace|auto|ask|reset]" :help "Auto blocks ungranted host actions without interrupting work"
   :suggest (fn [_ arg] (commands/matching arg ["workspace" "auto" "ask" "reset"]))
   :run (fn [{:keys [say]} arg]
          (when arg
            (client/permit! (keyword arg))
            (when (= arg "auto") (client/tell! :withdraw :skip)))
          (let [{:keys [policy] :as session} @client/current]
            (say (str (summary session)
                      (when-not arg
                        (apply str (map #(str "\n  " (pr-str %)) (concat (:commands @policy) (:grants @policy)))))))))})
