(ns parensail.permissions)

;; One grant covers one concrete operation, never a prefix, a program, or a shell.
;; In particular, an MCP server's input map is part of the decision.
(def ^:dynamic *unattended* false)

(defn policy [{:keys [read-only? ask auto yes interactive? allowed-commands]}]
  (when-not (every? #(and (vector? %) (seq %) (every? string? %)) allowed-commands)
    (throw (ex-info "Each allowed command must be an exact argument vector." {})))
  (atom {:mode (cond read-only? :read-only
                     ask :ask
                     auto :auto
                     (or interactive? yes) :workspace
                     :else :ask)
         :grants #{}
         :commands (set allowed-commands)}))

(defn change! [policy mode]
  (when-not (#{:ask :workspace :auto :reset} mode)
    (throw (ex-info "Use /permissions workspace, auto, ask or reset." {})))
  (when (and (= :read-only (:mode @policy)) (not= mode :reset))
    (throw (ex-info "This is a read-only session." {})))
  (swap! policy #(case mode
                   :reset (assoc % :grants #{} :commands #{})
                   :ask (assoc % :mode :ask :grants #{} :commands #{})
                   (assoc % :mode mode))))

(defn unattended? [policy]
  (or (= :auto (:mode @policy)) *unattended*))

(defn authorize! [policy approve action]
  (let [{:keys [mode grants commands]} @policy]
    (cond
      (:cell action) (or (not= mode :ask) (true? (approve action)))
      (= mode :read-only) false
      (contains? grants action) true
      (and (:outside-sandbox action) (contains? commands (:outside-sandbox action))) true
      ;; This is a tool error, not a user refusal: a background task can still
      ;; finish unrelated work and report what it couldn't do.
      (unattended? policy)
      (throw (ex-info "Not run: no grant for this host action in unattended mode. Continue other work and report the limitation." {}))
      :else (let [answer (approve action)]
              (when (= :session answer) (swap! policy update :grants conj action))
              (or (true? answer) (= :session answer))))))
