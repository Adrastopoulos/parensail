(ns parensail.commands.chat.reload)

(def command
  {:help "Restart the installed runtime and resume" :lane :idle
   :run (fn [{{:keys [state store id settings]} :session} _]
          (let [file (System/getProperty "parensail.restart")]
            (when-not (and file store (or (:pending @state) (seq (:messages @state))))
              (throw (ex-info "Reload requires a saved conversation and the parensail launcher." {})))
            (spit file (pr-str (cond-> {:resume id}
                                 (:switched? settings) (assoc :directory (:workspace settings) :switched? true))))
            :reload))})
