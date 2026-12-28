(ns parensail.commands.models.effort
  (:require [parensail.client :as client]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(def ^:private levels ["default" "low" "medium" "high" "xhigh"])

(def command
  {:args "[level]" :help "Show or set reasoning effort · Shift+Tab to cycle"
   :suggest (fn [_ part] (commands/matching part (map keyword levels)))
   :run (fn ([{:keys [session]}] (or (:effort @(:state session)) "default"))
          ([{:keys [session]} level]
           (let [current (or (:effort @(:state session)) "default")
                 level (if (= "cycle" level)
                         (get levels (inc (.indexOf ^java.util.List levels current)) "default")
                         level)]
             (when-not (and (string? level) (re-matches #"[a-z][a-z0-9_-]*" level)) (throw (ex-info "Usage: (effort :high)" {})))
             (client/set-effort! (when-not (= level "default") level))
             level)))
   :show (fn [{:keys [ui]} level] (term/note! ui (str "Effort: " level)))})
