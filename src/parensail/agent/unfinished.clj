(ns parensail.agent.unfinished
  "Cells, commands and watches end with this process, but what they did before
  stays. The ledger names those that run, and those that ended without the model
  having heard of it. After a crash the next process tells the model, which checks
  first. Nothing runs a second time by itself, except a watch: it only reads, and
  goes on in the next process, also after an orderly end of this one. Agents and messages to other chats
  have entries of their own in the ledger, and go on."
  (:require [parensail.agent.jobs :as jobs]
            [parensail.session.ledger :as ledger]))

(defn- phase
  "What the ledger should have about an entry of the table, or nil."
  [{:keys [kind state pending?]}]
  (when (#{:cell :command :watch} kind)
    (cond (= :running state) :running
          pending? :ended)))

(defn- save! [{:keys [ledger background saved]} id {:keys [kind label again] :as entry}]
  (let [now (phase entry)]
    (when-not (or (= now (@saved id))
                  ;; The table closes and takes the watch with it, but nobody has stopped the watch.
                  (and again (nil? now) (= :running (@saved id)) (jobs/closed? background)))
      (case now
        :running (ledger/put! ledger :jobs id (cond-> {:kind kind :label label} again (merge (select-keys entry [:again :quiet?]))))
        :ended (ledger/put! ledger :jobs id {:text (jobs/report entry)})
        ;; A job that ended without news was stopped. Of one that ended with news,
        ;; heard! decides.
        nil (when (= :running (@saved id)) (ledger/remove! ledger :jobs id)))
      (when-not (and (nil? now) (= :ended (@saved id)))
        (swap! saved #(if now (assoc % id now) (dissoc % id)))))))

(defn- save-all! [{:keys [background saved] :as env}]
  (locking saved
    (doseq [[id entry] (:entries @background)] (save! env id entry))))

(defn- left [id {:keys [kind label text]}]
  (or text
      (str "The " (name kind) " " id " (" label ") was running when Parensail ended. It is not known how far it came. "
           (if (= :watch kind) "Start it again if you still need it." "Check what it did before you repeat it."))))

(defn open
  "Keeps the ledger in step with the table from now on, and tells what an earlier
  process of the chat left. again! gets the ID and the saved entry of a watch, and
  returns whether it goes on."
  [ledger background again!]
  (let [env {:ledger ledger :background background :saved (atom {})}]
    (when ledger (add-watch background ::ledger (fn [& _] (save-all! env))))
    (doseq [[id entry] (ledger/entries ledger :jobs)]
      (when-not (and (:again entry) (again! id entry))
        (swap! (:saved env) assoc id :ended)
        (jobs/tell! background {:id id :text (left id entry)})))
    env))

(defn heard!
  "Forgets what the model has heard. Call it when a save of the conversation
  includes what the model was told."
  [{:keys [ledger background saved]}]
  (locking saved
    (let [open? (set (jobs/ready background))]
      (doseq [[id phase] @saved :when (and (= :ended phase) (not (open? id)))]
        (ledger/remove! ledger :jobs id)
        (swap! saved dissoc id)))))
