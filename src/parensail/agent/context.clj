(ns parensail.agent.context
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]))

(def ^:private progress-chars 4096)

(def default-capacity
  "The characters of one request while nothing tells the window of its model."
  81920)

(defn- share
  "The part of a capacity for older answers. Tool rounds get the rest."
  [n]
  (quot n 5))

(defn size
  "What messages count in a request, in UTF-16 units."
  [messages]
  (transduce (map (fn [{:keys [content file-preview tool_calls] :as message}]
                    (transduce (map #(count (get-in % [:function :arguments]))) +
                               (+ (count content) (count file-preview) (attachment/cost message))
                               tool_calls)))
             + messages))

(defn long?
  "Whether a history of this size could lose something if its model had the default capacity."
  [size]
  (> size (share default-capacity)))

(defn capacity
  "The characters that one request to model can have. Its window is in tokens, which
  only the endpoint can count, so measured is an earlier request with its size as
  :chars and the :tokens that the endpoint reported. Without one, each character
  counts as a token, which is more than text takes. A fifth of the window stays free
  for the reply, and for text that takes more tokens than the measured request."
  [window model measured]
  (if window
    (let [usable (quot (*' 4 window) 5)
          {:keys [chars tokens]} (when (= model (:model measured)) measured)]
      (if tokens (quot (*' usable chars) tokens) usable))
    default-capacity))

(defn budgets
  "The most characters of tool rounds, and of older answers, in a request with this
  capacity. Instructions and the user's words always stay, so both share the rest.
  A setting replaces either one."
  [{:keys [tool-history-chars answer-history-chars]} capacity messages]
  (let [fixed (size (eduction (filter #(#{"system" "user"} (:role %))) (map #(dissoc % :file-preview)) messages))
        free (max 0 (- capacity fixed))]
    [(or tool-history-chars (- free (share free)))
     (or answer-history-chars (share free))]))

(defn- progress [text remaining]
  (if (<= (count text) remaining)
    text
    ;; Mark a partial note and don't cut a UTF-16 surrogate pair in half.
    (let [end (dec remaining)]
      (str (subs text 0 (if (Character/isLowSurrogate (.charAt ^String text end))
                          (dec end) end)) "…"))))

(def ^:private notice
  "Older exchanges omitted. If needed, use (session/recent) for the action list and (session/recall query-or-index) for exact evidence. Check current files before acting.")

(defn- tool-window [messages budget]
  (loop [i (dec (count messages)), pending 0, rounds 0, chars 0, keep-from 0]
    (if (neg? i)
      [0 rounds chars]
      (let [{:keys [role content tool_calls] :as message} (nth messages i)]
        (cond
          (= role "tool") (recur (dec i) (+ pending (count content) (attachment/cost message)) rounds chars keep-from)
          (:file-preview message)
          (let [total (+ chars (count (:file-preview message)))]
            (if (and (pos? chars) (> total budget))
              [keep-from rounds chars]
              (recur (dec i) pending rounds total i)))
          (and (= role "assistant") (seq tool_calls))
          (let [total (+ chars pending (count content)
                         (reduce + 0 (map #(count (get-in % [:function :arguments])) tool_calls)))]
            (if (and (pos? rounds) (> total budget))
              [keep-from rounds chars]
              (recur (dec i) 0 (inc rounds) total i)))
          :else (recur (dec i) pending rounds chars keep-from))))))

(defn- reduced-history [kept]
  ;; Native reasoning is valid only with the original preceding messages.
  (let [wire (if (= "system" (:role (first kept)))
               (cons (update (first kept) :content str "\n" notice) (rest kept))
               (cons {:role "system" :content notice} kept))]
    (mapv #(with-meta % nil) wire)))

(defn- answers [messages budget]
  (loop [i (dec (count messages)), latest nil, older 0, dropped #{}]
    (if (neg? i)
      [dropped (+ (or latest 0) older)]
      (let [{:keys [role content tool_calls]} (nth messages i)]
        (if (and (= role "assistant") (not (seq tool_calls)))
          (let [n (count content)]
            (cond
              (nil? latest) (recur (dec i) n older dropped)
              (<= (+ older n) budget) (recur (dec i) latest (+ older n) dropped)
              :else (recur (dec i) latest older (conj dropped i))))
          (recur (dec i) latest older dropped))))))

(defn- compact [messages keep-from dropped]
  ;; Only evicted rounds contribute to the separate progress budget.
  (loop [i (dec (count messages)), remaining progress-chars, kept (), omitted 0]
    (if (neg? i)
      {:messages (reduced-history kept) :omitted-rounds omitted}
      (let [{:keys [role content tool_calls] :as message} (nth messages i)]
        (cond
          ;; Dropping a file snapshot must never remove the user's request.
          (and (< i keep-from) (:file-preview message))
          (recur (dec i) remaining (conj kept (dissoc message :file-preview)) omitted)

          (or (contains? dropped i) (and (< i keep-from) (= role "tool")))
          (recur (dec i) remaining kept omitted)

          (and (< i keep-from) (= role "assistant") (seq tool_calls))
          (if (and (pos? remaining) (not (str/blank? content)))
            (let [note (progress content remaining)]
              (recur (dec i) (- remaining (count note))
                     (conj kept {:role "assistant" :content note}) (inc omitted)))
            (recur (dec i) remaining kept (inc omitted)))

          :else (recur (dec i) remaining (conj kept message) omitted))))))

(defn project
  "Project a complete transcript vector for the model, not for checkpointing.
  Keep a contiguous suffix of whole tool rounds, always including the latest.
  Keep the latest ordinary answer plus whole older answers that fit, newest
  first. Counts include the latest answer. Budgets are UTF-16 units."
  ([messages tool-budget] (project messages tool-budget (share default-capacity)))
  ([messages tool-budget answer-budget]
   (let [[keep-from rounds chars] (tool-window messages tool-budget)
         [dropped answer-chars] (answers messages answer-budget)]
     (assoc (if (or (pos? keep-from) (seq dropped))
              (compact messages keep-from dropped)
              {:messages messages :omitted-rounds 0})
            :kept-rounds rounds :kept-tool-chars chars
            :kept-answer-chars answer-chars :omitted-answers (count dropped)))))

(defn advance
  "Extend a projection within one turn. Both vectors are full transcripts; after
  adds one complete tool round and optional steering. A budget can grow from one
  round to the next, but what an earlier round omitted stays out until the next turn."
  [previous before after tool-budget answer-budget]
  (let [suffix (subvec after (count before))
        [_ _ charge] (tool-window suffix tool-budget)
        total (+ (:kept-tool-chars previous) charge)]
    (if (> total tool-budget)
      ;; With nonnegative charges, this tighter window cannot revive older rounds.
      (project after (quot (*' 3 tool-budget) 4) answer-budget)
      (-> previous
          (assoc :messages (if (identical? (:messages previous) before)
                             after
                             (into (:messages previous) suffix))
                 :kept-tool-chars total)
          (update :kept-rounds inc)))))
