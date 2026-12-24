(ns parensail.commands.chat.reload
  (:require [parensail.session :as session]))

(def command
  {:help "Restart the current launcher and resume with a fresh REPL" :lane :idle
   :run (fn [{{:keys [id settings] :as session} :session} _]
          (let [file (System/getProperty "parensail.restart")]
            (when-not (session/reloadable? session)
              (throw (ex-info "Reload requires a saved conversation and the parensail launcher." {})))
            (spit file (pr-str (cond-> {:resume id}
                                 (:switched? settings) (assoc :directory (:workspace settings) :switched? true))))
            :reload))})
