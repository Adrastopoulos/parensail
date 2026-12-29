(ns parensail.session.memory
  "What later sessions remember. The memory is the facts on this computer. A
  person can add a server that other tools share, through an adapter. Sessions
  use only this namespace and cannot tell where a fact came from."
  (:require [clojure.string :as str]
            [parensail.session.memory.facts :as facts]
            [parensail.session.memory.hindsight :as hindsight]))

(def ^:private adapters
  "Shared memories by the :type in :memory {:shared ...}. Each takes the options
  of open with its own configuration. It returns functions that never wait for
  the server: :recall! starts a search, :late! takes its result once, :completed!
  receives the messages of a turn, and :close! ends the session. Only :find!
  waits, because the agent asked."
  {:hindsight hindsight/open})

(defn open
  "Takes :settings, the :project that identifies the repository, :session-id,
  :clients for MCP, :keep? when the conversation is saved, its earlier :messages
  and :on-problem."
  [{:keys [settings project session-id messages] :as options}]
  (let [{:keys [type] :as config} (when (map? (:memory settings)) (get-in settings [:memory :shared]))
        adapter (when config
                  (or (adapters type)
                      (throw (ex-info (str "Unknown :type of shared memory. Use one of " (str/join ", " (keys adapters)) ".") {}))))]
    {:facts (facts/open settings project messages)
     :session-id session-id
     :shared (when adapter (adapter (assoc options :config config)))}))

(defn- combine [found]
  (when-let [found (seq (remove nil? found))]
    {:count (reduce + (map :count found)) :text (str/join "\n\n" (map :text found))
     :undo! (fn [] (run! #((:undo! %)) found))}))

(defn late!
  "What a shared memory found since the last call, as {:text :count}, or nil."
  [{:keys [shared]}]
  (when shared ((:late! shared))))

(defn recall!
  "What matters for a new prompt, as {:text :count :undo!}, or nil. Call :undo! if
  the agent did not receive it, so that it is given again."
  [{:keys [facts shared] :as memory} prompt]
  (let [earlier (late! memory)]
    (when shared ((:recall! shared) prompt))
    (combine [(facts/recall! facts prompt) earlier])))

(defn completed! [{:keys [shared]} messages]
  (when shared ((:completed! shared) messages)))

(defn close! [{:keys [shared]}]
  (when shared ((:close! shared))))

(defn all [{:keys [facts]}] (facts/all facts))
(defn forget! [{:keys [facts]} id] (facts/forget! facts id))
(defn operations [{:keys [facts session-id shared]}]
  (cond-> (facts/operations facts session-id)
    shared (update-in ["memory/find" :invoke]
                      (fn [find-facts] (fn [query] {:facts (find-facts query) :shared ((:find! shared) query)})))))
