(ns parensail.commands.models.effort
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.terminal :as term]))

(defn- levels
  "The levels that a model accepts, or the usual ones if its endpoint does not say."
  [known]
  (into ["default"] (or known ["low" "medium" "high" "xhigh" "max"])))

(def command
  {:args "[level]" :help "Show or set reasoning effort · Shift+Tab to cycle" :echo-on-run? true
   :suggest (fn [{:keys [efforts]} part] (commands/matching part (map keyword (levels (when efforts (efforts))))))
   :run (fn ([{:keys [session]}] (or (:effort @(:state session)) "default"))
          ([{:keys [session bench]} level]
           (let [{:keys [model effort]} @(:state session)
                 known ((:efforts bench) model)
                 levels (levels known)
                 level (if (= "cycle" level)
                         (get levels (inc (.indexOf ^java.util.List levels (or effort "default"))) "default")
                         level)]
             (when-not (and (string? level) (re-matches #"[a-z][a-z0-9_-]*" level)) (throw (ex-info "Usage: (effort :high)" {})))
             (when (= "persistent" level)
               (throw (ex-info "Persistent is a way to work on a long task, not an effort level. Use (persist \"8h\" \"goal\")." {})))
             (when (and known (not (some #{level} levels)))
               (throw (ex-info (str model " accepts these effort levels: " (str/join ", " levels) ".") {})))
             (client/call! :set-effort (when-not (= level "default") level))
             level)))
   :show (fn [{:keys [ui]} level] (term/note! ui (str "Effort: " level)))})
