(ns parensail.self
  "The session's public inspection and live development operations."
  (:require [clojure.string :as str]
            [parensail.host :as host]
            [parensail.introspection :as introspection]
            [parensail.live :as live]))

(defn- inspect [image operations]
  (let [override (fn [name]
                   (when (string? name)
                     (live/definition image (if (str/starts-with? name "/") (str "live" name) name))))
        wrap (fn [op f]
               (let [original (get-in operations [op :invoke])]
                 (fn [& args]
                   (if-let [entry (override (first args))]
                     (f entry (or (second args) 0))
                     (apply original args)))))]
    (-> operations
        (assoc-in ["self/source" :invoke]
                  (wrap "self/source" (fn [{:keys [target source]} offset]
                                        (introspection/source-page {:name target :kind "live" :source source} offset))))
        (assoc-in ["self/doc" :invoke]
                  (wrap "self/doc" (fn [{:keys [target checks]} _]
                                     {:name target :kind "live" :examples (take 3 checks)})))
        (assoc-in ["self/references" :invoke]
                  (wrap "self/references"
                        (fn [{:keys [target]} offset]
                          (if (str/starts-with? target "live/")
                            {:name target :command (subs target 4) :analysis "Registered live command; no static callers."}
                            ((get-in operations ["self/references" :invoke]) target offset))))))))

(defn- describe-commands [registry image]
  (let [all #(merge registry (live/commands image))]
    {:usage "(runtime/commands) list available slash commands, or (runtime/commands \"/resume\") for syntax and behavior. Only the operator runs commands."
     :invoke (fn
               ([] (vec (keys (all))))
               ([name] (if-let [cmd (get (all) name)]
                         (select-keys cmd [:name :section :args :help :lane])
                         (throw (ex-info "No such command in this client. See (runtime/commands)." {})))))}))

(defn operations [functions image registry approve]
  (let [inspection (introspection/operations functions)]
    (cond-> (assoc inspection "self/status"
                   {:usage "(self/status) editable functions, active commands, persistence and recovery"
                    :invoke #(live/status image)})
      registry (assoc "runtime/commands" (describe-commands registry image))
      image (as-> ops
                  (assoc (inspect image ops)
                         "self/call" {:usage "(self/call name & args) call a live function. A live/NAME command accepts one string."
                                      :invoke (fn [name & args] (live/call! image name (vec args)))}
                         "self/redefine!"
                         {:usage (str "(self/redefine! \"live/shout\" \"(defn shout [s] (str/upper-case s))\""
                                      " [{:args [\"hi\"] :expect \"HI\"}]) adds /shout immediately. Or replace one editable"
                                      " parensail.views function. One defn string, exact examples, plain text result."
                                      " Runs read-only; verify behavior with self/call. Temporary until saved.")
                          :invoke (fn [name source checks]
                                    (live/apply-proposal! image (live/propose image name source checks)))}
                         "self/verify!" {:usage "(self/verify!) replay the active definitions and all examples in a fresh sandbox"
                                         :invoke #(live/verify! image)}
                         "self/rollback!" {:usage "(self/rollback!) restore the previous verified live image; does not change files"
                                           :invoke #(live/restore! image false)}
                         "self/persist!" {:usage "(self/persist!) request permission to save verified definitions privately for this directory's --dev runs"
                                          :invoke #(live/persist! image (partial host/approve! approve))})))))
