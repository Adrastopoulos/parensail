(ns parensail.commands.models.model
  (:require [clojure.string :as str]
            [parensail.client :as client]))

(def command
  ;; Enter opens the list, and Enter again takes the marked model. The current one
  ;; comes first, so opening the list by accident changes nothing.
  {:args "[ID]" :help "Choose the model" :lane :setting :pick? true
   :suggest (fn [{:keys [models model model-details]} arg]
              (when models
                (let [part (str/lower-case (str/trim arg))]
                  (for [id (sort-by #(not= model %) (models)) :when (str/includes? (str/lower-case id) part)]
                    [id (when model-details (model-details id))]))))
   :run (fn [{:keys [session say]} arg]
          (cond
            (or (not arg) (= arg (:model @(:state session)))) (say (str "Model: " (:model @(:state session))))
            (re-matches #"\S+" arg) (do (client/set-model! arg) (say (str "Model: " arg)))
            :else (say "Usage: /model ID")))})
