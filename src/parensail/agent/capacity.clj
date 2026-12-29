(ns parensail.agent.capacity
  "How much text one request to the model of a turn can have."
  (:require [parensail.config :as config]
            [parensail.agent.context :as context]
            [parensail.provider :as provider])
  (:import [clojure.lang ExceptionInfo]))

(defn- listed-window [connection model]
  ;; Without an answer the window is unknown, which is no reason to stop a turn.
  (try (some #(when (= model (:id %)) (:context-window %)) (provider/catalog connection))
       (catch ExceptionInfo _ nil)))

(defn of
  "Returns a function from the size of the history to the characters that one request
  can have. measured is the atom of `provider/completer`. When no setting tells the
  window, it asks the endpoint, once, and only if the history is long enough to matter.
  It calls unlisted! each time when nobody tells the window then."
  [{:keys [connection model-window] :as settings} model measured unlisted!]
  (let [listed (delay (listed-window connection model))]
    (fn [size]
      (let [long? (context/long? size)
            window (or (if model-window (model-window model) (config/context-window settings model))
                       (when long? @listed))]
        (when (and long? (nil? window)) (unlisted!))
        (context/capacity window model @measured)))))
