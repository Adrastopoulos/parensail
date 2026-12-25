(ns parensail.commands.models.effort
  (:require [parensail.commands :as commands]
            [parensail.client :as client]
            [parensail.terminal :as term]))

(def ^:private levels ["default" "low" "medium" "high" "xhigh"])

(defn- change! [level]
  (client/set-effort! (when-not (= level "default") level)))

(defn- cycle! [session]
  (let [current (or (:effort @(:state session)) "default")
        index (.indexOf ^java.util.List levels current)]
    (change! (get levels (inc index) "default"))))

(def command
  {:args "[LEVEL]" :help "Show or set reasoning effort · Shift+Tab to cycle"
   :suggest (fn [_ arg] (commands/matching arg levels))
   :run (fn [{:keys [ui session say]} arg]
          (cond
            (not arg) (say (or (:effort @(:state session)) "default"))
            (= :cycle arg) (do (cycle! session) (term/refresh! ui))
            (re-matches #"[a-z][a-z0-9_-]*" arg) (do (change! arg) (say (str "Effort: " arg)))
            :else (say "Usage: /effort LEVEL")))})
