(ns parensail.commands.models.model
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(def command
  ;; Enter opens the list, and Enter again takes the marked model. The current one
  ;; comes first, so opening the list by accident changes nothing.
  {:args "[\"id\"]" :help "Choose the model" :lane :setting :pick? true :echo-on-run? true
   :suggest (fn [{:keys [models model model-details]} part]
              (when models
                (let [part (str/lower-case (str/trim part))]
                  (for [id (sort-by #(not= model %) (models)) :when (str/includes? (str/lower-case id) part)]
                    [id (when model-details (model-details id))]))))
   :run (fn ([{:keys [session]}] (:model @(:state session)))
          ([_ id]
           (when-not (and (string? id) (re-matches #"\S+" id)) (throw (ex-info "Usage: (model \"id\")" {})))
           (client/call! :set-model id)
           id))
   :show (fn [{:keys [ui]} id] (term/note! ui (str "Model: " id)))})
