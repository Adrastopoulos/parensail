(ns parensail.commands.models.models
  (:require [clojure.string :as str]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.terminal :as term]))

(def command
  {:rest 0 :args "[FILTER]" :help "List available models and known context windows"
   :run (fn [{:keys [session bench]} & [part]]
          (let [current (:model @(:state session))]
            (vec (for [id ((:list! bench)) :when (str/includes? (str/lower-case id) (str/lower-case (or part "")))
                       :let [window ((:window bench) id)]]
                   (cond-> {:id id} window (assoc :window window) (= id current) (assoc :current true))))))
   :show (fn [{:keys [ui]} models]
           (term/message! ui (if (seq models)
                               (str/join "\n" (for [{:keys [id window current]} models]
                                                (str (if current "› " "  ") id (when window (str "  " (ribbon/tokens window))))))
                               "No matching models.")))})
