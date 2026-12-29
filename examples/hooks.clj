;; An example for :hooks-file. It keeps helper agents from using up a budget: it reads
;; a forecast now and then, and refuses new helpers while the budget would run out
;; before it is renewed. The last value of the file is the map of hooks.
(require '[clojure.data.json :as json]
         '[clojure.java.shell :as shell]
         '[clojure.string :as str])

(def forecast-command
  "Prints JSON such as {\"left\": 120, \"per_hour\": 10, \"hours_to_renewal\": 24}."
  ["budget-forecast" "--json"])

(def forecast "The last forecast, or why there is none as :problem." (atom {:problem "not read yet"}))

(defn refresh! [_]
  (reset! forecast
          (try (let [{:keys [exit out err]} (apply shell/sh forecast-command)]
                 (if (zero? exit)
                   (json/read-str out :key-fn keyword)
                   {:problem (str/trim err)}))
               (catch java.io.IOException e {:problem (ex-message e)}))))

(defn runs-dry? [{:keys [left per_hour hours_to_renewal]}]
  (boolean (and left per_hour (< left (* per_hour hours_to_renewal)))))

(defn describe [{:keys [left per_hour hours_to_renewal problem] :as now}]
  (if problem
    (str "The budget forecast is missing (" problem "). Helpers are allowed.")
    (str "Budget: " left " left, " per_hour " used per hour, renewed in " hours_to_renewal " hours. "
         (if (runs-dry? now) "New helpers are on hold." "Helpers are allowed."))))

{:session-start refresh!
 :timers {"forecast" {:every 1800 :run refresh!}}
 :before-call (fn [{:keys [function]}]
                (when (and (= "agent/spawn" function) (runs-dry? @forecast))
                  (str (describe @forecast) " Finish the work yourself, without a helper.")))
 :after-call (fn [{:keys [function]}]
               (when (and (= "agent/spawn" function) (:problem @forecast))
                 (describe @forecast)))
 :functions {"budget/show" {:usage "(budget/show) reads the forecast and tells whether new helpers are allowed"
                            :invoke (fn [] (describe (refresh! nil)))}}}
