(ns parensail.session.transcript
  "Cross-session inspection is not a session switch. No replay, no journal
  writer, no REPL, no global list of titles in the model's context."
  (:require [clojure.string :as str]
            [parensail.session.history :as history]
            [parensail.workspace.host :as host]
            [parensail.agent.recall :as recall]))

(defn latest [messages n]
  (->> (rseq messages)
       (keep-indexed (fn [i {:keys [content skipped? role]}]
                       (when (and (not skipped?) (#{"assistant" "user"} role) (not (str/blank? content)))
                         {:index (- (count messages) i) :role role :content content})))
       (take n) reverse vec))

(defn select
  "What a person asked to see of a chat: the end, one message by number, or a search."
  [messages what]
  (cond (nil? what) (latest messages 20)
        (integer? what) [(recall/read-message messages what)]
        :else (vec (recall/search messages what))))

(defn- clip [{:keys [content] :as item} offset limit]
  (let [end (min (count content) (+ offset limit))]
    (when (> offset (count content))
      (throw (ex-info "Offset is past the end of this message." {})))
    (cond-> (assoc item :content (subs content offset end))
      (< end (count content)) (assoc :next end))))

(defn select-text
  "The last messages, those with a text, or one page of the message with a number."
  [messages selection offset]
  (cond
    (and (nil? selection) (nil? offset)) (mapv #(clip % 0 1250) (latest messages 8))
    (and (pos-int? selection) (or (nil? offset) (nat-int? offset)))
    (clip (recall/read-message messages selection) (or offset 0) 9000)
    (and (string? selection) (nil? offset)) (recall/search messages selection)
    :else (throw (ex-info "Use an ID, optionally followed by search text or a message number and offset." {:argument true}))))

(defn operations [{:keys [approve] :as settings}]
  (let [authorize! (fn [selector selection]
                     (when-not (and (string? selector) (re-matches #"(?i)[0-9a-f]{8}[0-9a-f-]{0,28}" selector))
                       (throw (ex-info "Supply a session ID or at least its first eight characters." {:argument true})))
                     ;; Don't even reveal existence, title or directory without consent.
                     (host/approve! approve {:read-session selector :selection selection}))
        share (fn [selector selection offset]
                (authorize! selector (cond (nil? selection) "Last eight user and assistant messages"
                                           (string? selection) (str "Search: " selection)
                                           :else (str "Message #" selection " at offset " (or offset 0))))
                (let [{:keys [id messages]} (history/read-snapshot settings selector)]
                  {:id id :read-only true :messages (select-text messages selection offset)}))]
    {"session/find" {:usage "(session/find id) approved metadata for a saved conversation in any directory by ID prefix."
                     :invoke (fn [selector]
                               (authorize! selector "Title, model and last working directory")
                               (select-keys (history/locate settings selector)
                                            [:id :workspace :local? :model :title :updated-at :interrupted?]))}
     "session/history" {:usage (str "(session/history id) read another chat's last eight messages with consent;"
                                    " (session/history id text) search, (session/history id n [offset]) read #n, continue at :next."
                                    " Does not switch conversations.")
                        :invoke (fn ([id] (share id nil nil))
                                  ([id selection] (share id selection nil))
                                  ([id n offset] (share id n offset)))}}))
