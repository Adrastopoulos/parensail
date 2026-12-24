(ns parensail.commands.models.model
  (:require [clojure.string :as str]
            [parensail.session :as session]))

(def command
  {:args "[ID]" :help "Show or change the model" :lane :setting
   :suggest (fn [{:keys [models model-details]} arg]
              (when models
                (let [part (str/lower-case arg)]
                  (for [id (models) :when (str/includes? (str/lower-case id) part)]
                    [id (when model-details (model-details id))]))))
   :run (fn [{:keys [session say]} arg]
          (cond
            (not arg) (say (:model @(:state session)))
            (re-matches #"\S+" arg) (do (session/set-model! session arg) (say (str "Model: " arg)))
            :else (say "Usage: /model ID")))})
