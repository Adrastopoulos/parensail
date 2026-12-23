(ns parensail.permissions)

;; One grant covers one concrete operation, never a prefix, a program, or a shell.
;; In particular, an MCP server's input map is part of the decision.
(defn policy [{:keys [read-only? ask yes interactive? allowed-commands]}]
  (when-not (every? #(and (vector? %) (seq %) (every? string? %)) allowed-commands)
    (throw (ex-info "Each allowed command must be an exact argument vector." {})))
  (atom {:mode (cond read-only? :read-only
                     ask :ask
                     (or interactive? yes) :workspace
                     :else :ask)
         :grants #{}
         :commands (set allowed-commands)}))

(defn change! [policy mode]
  (when-not (#{:ask :workspace :reset} mode)
    (throw (ex-info "Use /permissions ask, workspace or reset." {})))
  (when (and (= :read-only (:mode @policy)) (not= mode :reset))
    (throw (ex-info "This is a read-only session." {})))
  (swap! policy #(cond-> (assoc % :grants #{} :commands #{}) (not= :reset mode) (assoc :mode mode))))

(defn authorize! [policy approve action]
  (let [{:keys [mode grants commands]} @policy]
    (cond
      (:cell action) (or (not= mode :ask) (true? (approve action)))
      (= mode :read-only) false
      (contains? grants action) true
      (and (:outside-sandbox action) (contains? commands (:outside-sandbox action))) true
      :else (let [answer (approve action)]
              (when (= :session answer) (swap! policy update :grants conj action))
              (or (true? answer) (= :session answer))))))
