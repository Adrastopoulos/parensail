(ns parensail.agent.unfinished
  "Cells and commands end with this process, but what they did before
  stays. The ledger names those that run, and those that ended without the model
  having heard of it. After a crash the next process tells the model, which checks
  first. Nothing runs a second time by itself. Agents and messages to other chats
  have entries of their own in the ledger, and go on."
  (:require [parensail.agent.jobs :as jobs]
            [parensail.session.ledger :as ledger]
            [parensail.workspace.process :as process]))

(defn- phase
  "What the ledger should have about an entry of the table, or nil."
  [{:keys [kind state stopping?]} news?]
  (when (#{:cell :command} kind)
    (cond (or stopping? (= :running state)) :running
          news? :ended)))

(defn- save! [{:keys [ledger background saved]} id {:keys [kind label] :as entry}]
  (let [now (phase entry (jobs/news? background id))]
    ;; What ends together with this process did not end by itself.
    (when-not (or (= now (@saved id)) (process/shutting-down?))
      (case now
        :running (ledger/put! ledger :jobs id {:kind kind :label label})
        :ended (ledger/put! ledger :jobs id {:text (jobs/report entry)})
        ;; A job that ended without news was stopped. Of one that ended with news,
        ;; heard! decides.
        nil (when (= :running (@saved id)) (ledger/remove! ledger :jobs id)))
      (when-not (and (nil? now) (= :ended (@saved id)))
        (swap! saved #(if now (assoc % id now) (dissoc % id)))))))

(defn- save-all! [{:keys [background saved] :as env}]
  (locking saved
    (doseq [[id entry] (:entries @background)] (save! env id entry))))

(defn- left [id {:keys [kind label cut?]}]
  (str "The " (name kind) " " id " (" label ") "
       (if cut? "did not react when Parensail closed, and was ended with its processes." "was running when Parensail ended.")
       " It is not known how far it came."))

(defn open
  "Keeps the ledger in step with the table from now on, and tells the model and the
  person what an earlier process of the chat left."
  [ledger background event!]
  (let [env {:ledger ledger :background background :saved (atom {})}]
    (doseq [[id {:keys [text] :as entry}] (ledger/entries ledger :jobs)]
      (swap! (:saved env) assoc id :ended)
      (when-not text (event! {:type :notice :text (left id entry)}))
      (jobs/tell! background {:id id :text (or text (str (left id entry) " Check what it did before you repeat it."))}))
    (when ledger (add-watch background ::ledger (fn [& _] (save-all! env))))
    env))

(defn cut!
  "Notes what did not react to the end of the chat, for the next start."
  [ledger entries]
  (doseq [{:keys [id kind label]} entries :when (#{:cell :command} kind)]
    (ledger/put! ledger :jobs id {:kind kind :label label :cut? true})))

(defn heard!
  "Forgets what the model has heard. Call it when a save of the conversation
  includes what the model was told."
  [{:keys [ledger background saved]}]
  (locking saved
    (let [open? (set (jobs/ready background))]
      (doseq [[id phase] @saved :when (and (= :ended phase) (not (open? id)))]
        (ledger/remove! ledger :jobs id)
        (swap! saved dissoc id)))))
