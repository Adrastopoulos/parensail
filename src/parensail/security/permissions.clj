(ns parensail.security.permissions
  "Which action runs, which asks and which never runs. That follows from the mode of a chat,
  the rules of the settings and the project, and what the person allowed for this session."
  (:require [clojure.string :as str]
            [parensail.security.rules :as rules]))

(def ^:dynamic *unattended* false)

(defn- alike
  "What an answer for the session covers when no rule names it."
  [{:keys [peer] :as action}]
  (if peer {:peer peer} action))

(defn scopes
  "What a person can allow besides this one action: for the :session, and for each later
  one of the :project. Each has the :rules that say it, or only the action :alike."
  [{:keys [cell operator? save-definitions widen control continue login outside-sandbox] :as action}]
  ;; Where a rule asks, no other answer than one for this time has an effect.
  (when-not (or cell operator? save-definitions widen control continue login (:rule (meta action)))
    (let [rules (rules/suggestions action)]
      (cond-> {:session (if (and rules (not outside-sandbox)) {:rules rules} {:alike (alike action)})}
        (and rules (not (:unsaved? (meta action)))) (assoc :project {:rules rules})))))

(defn- trusted
  "The rules for :trust of a server: true, or the names of tools."
  [servers]
  (mapcat (fn [[server {:keys [trust]}]]
            (cond (nil? trust) nil
                  (true? trust) (rules/suggestions {:mcp server :tool "*"})
                  (and (vector? trust) (every? string? trust)) (mapcat #(rules/suggestions {:mcp server :tool %}) trust)
                  :else (throw (ex-info (str "Expected true or a vector of tool names for :trust of " (name server) ".") {}))))
          servers))

(defn change-rules
  "Rules with one more under :allow, :ask or :deny. It leaves the other two. A nil kind
  removes it."
  [rules kind rule]
  (into {} (remove (comp empty? val))
        (cond-> (update-vals rules #(vec (remove #{rule} %)))
          kind (update kind (fnil conj []) rule))))

(defn policy
  "The permissions of a session in an atom. :permissions are the rules of the settings,
  :allow and :deny those of the command line, and :saved those of the project."
  [{:keys [read-only? ask auto full yes interactive? permissions allow deny saved mcp]}]
  (atom {:mode (cond read-only? :read-only
                     ask :ask
                     auto :auto
                     full :full
                     (or interactive? yes) :workspace
                     :else :ask)
         :rules (rules/check! (merge-with into {:allow (vec (trusted mcp))} (rules/check! permissions) {:allow (vec allow) :deny (vec deny)}))
         :saved (rules/check! saved)
         :session {:rules [] :alike #{}}}))

(defn typed-url?
  "Whether url is in what the person wrote, or is the start of such a URL. An
  agent can only leave parts out, so this cannot carry anything to the server."
  [texts url]
  (let [typed (mapcat #(re-seq #"https?://[^\s<>\"'`\\]+" %) (filter string? texts))]
    (boolean (some (fn [^String full]
                     (let [full (str/replace full #"[.,:;!?)\]}]+$" "")]
                       (and (str/starts-with? full url)
                            (or (= full url) (str/ends-with? url "/")
                                (contains? #{\? \# \; \/ \&} (.charAt full (count url)))))))
                   typed))))

(defn change! [policy mode]
  (when-not (#{:ask :workspace :auto :full :reset} mode)
    (throw (ex-info "Use (permissions :workspace), :full, :auto, :ask or :reset." {})))
  (when (and (= :read-only (:mode @policy)) (not= mode :reset))
    (throw (ex-info "This is a read-only session." {})))
  (swap! policy
         (fn [current]
           (cond-> current
             (#{:reset :ask} mode) (assoc :session {:rules [] :alike #{}})
             (not= mode :reset) (assoc :mode mode)
             (= [:reset :full] [mode (:mode current)]) (assoc :mode :workspace)))))

(defn unattended? [policy]
  (or (= :auto (:mode @policy)) *unattended*))

(defn- ask!
  "Asks the person, and keeps an answer for more than this action."
  [policy approve action]
  ;; This is a tool error, not a user refusal: a background task can still
  ;; finish unrelated work and report what it couldn't do.
  (when (unattended? policy)
    (throw (ex-info "Not run: no rule allows this action, and nobody can answer in unattended mode. Continue other work and report the limitation." {})))
  (let [answer (approve action)]
    (if-let [{:keys [rules alike]} (when (keyword? answer) (get (scopes action) answer))]
      (do (swap! policy (fn [now]
                          (cond alike (update-in now [:session :alike] conj alike)
                                (= :project answer) (update now :saved #(reduce (fn [saved rule] (change-rules saved :allow rule)) % rules))
                                :else (update-in now [:session :rules] into rules))))
          true)
      (true? answer))))

(defn rules-of
  "The rules that count for a policy, by :allow, :ask and :deny."
  [{:keys [rules saved]}]
  (into {} (remove (comp empty? val)) (merge-with into rules saved)))

(defn authorize!
  "Whether an action may run. Asks the person with approve, which returns true, false,
  :session or :project. A rule that denies counts in every mode."
  [policy approve action]
  (let [{:keys [mode session] :as now} @policy
        [verdict rule] (rules/decide (merge-with into {:allow (:rules session)} (rules-of now)) action)]
    (cond
      (:cell action) (or (not= mode :ask) (true? (approve action)))
      (= mode :read-only) false
      (= :deny verdict) (throw (ex-info (str "Not run: the permission rule " rule " denies this.") {}))
      (= :ask verdict) (ask! policy approve (vary-meta action assoc :rule rule))
      ;; Only the person selects this mode. A sign-in needs them anyway.
      (and (= mode :full) (not (:login action))) true
      (or (= :allow verdict) (contains? (:alike session) (alike action))) true
      :else (ask! policy approve action))))
