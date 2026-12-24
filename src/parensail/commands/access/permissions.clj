(ns parensail.commands.access.permissions
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.interaction :as interaction]
            [parensail.permissions :as permissions]))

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
   :run (fn [{:keys [session pending say]} arg]
          (let [policy (:policy session)]
            (when arg
              (permissions/change! policy (keyword arg))
              (when-let [request @pending]
                (when (and (= arg "auto") (not (get-in request [:action :operator?])))
                  (interaction/decide! pending (:token request) :skip))))
            (say (str (summary session)
                      (when-not arg
                        (apply str (map #(str "\n  " (pr-str %)) (concat (:commands @policy) (:grants @policy)))))))))})
