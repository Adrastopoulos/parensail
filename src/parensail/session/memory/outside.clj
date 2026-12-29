(ns parensail.session.memory.outside
  "Stores of facts that the person adds in the hooks file, such as the server of a
  team. A slow or broken one costs a limited time and one notice. Other people can
  write there, so what comes back is untrusted text: it is checked, cut to a size
  and put in one line. The ID of a fact here starts with the name of its store."
  (:require [clojure.string :as str]
            [parensail.hooks :as hooks]
            [parensail.workspace.web :as web]))

(def prompt-limit-ms "How long a prompt waits for facts." 3000)
(def ^:private pause-ms "How long prompts go without a store that failed." 60000)
(def ^:private text-limit 2000)

(defn- plain [text limit]
  ;; The model gets facts between such tags, which no fact may close.
  (web/clip (str/replace (web/one-line text) #"(?i)<(?=\s*/?\s*memory)" "‹") limit))

(defn- fact [scope {:keys [id text sources]}]
  (when (and (string? id) (re-matches #"[!-~&&[^<>\[\]\"\\]]{1,200}" id) (string? text))
    (let [text (plain text text-limit)]
      (when (seq text)
        {:id (str scope "/" id) :text text :scope scope
         :sources (into [] (comp (filter string?) (take 8) (map #(plain % 200))) (when (sequential? sources) sources))}))))

(defn- facts [scope limit found]
  (when-not (or (nil? found) (sequential? found)) (throw (ex-info "It did not return a list of facts." {})))
  (let [found (take limit found)
        known (into [] (keep #(when (map? %) (fact scope %))) found)]
    (when (and (seq found) (empty? known)) (throw (ex-info "Its facts need :id and :text." {})))
    known))

(defn- new-id [scope id]
  (:id (fact scope {:id id :text "x"})))

(def ^:private cannot
  {:list "cannot list its facts. Search it with (memory/find \"words\")."
   :save "takes no new facts."
   :correct "cannot correct a fact."
   :forget "cannot forget a fact. Remove it where that store keeps its facts."})

(defn- refuse! [scope text]
  (throw (ex-info (str "The store \"" scope "\" " text) {:refused true})))

(defn- ask!
  "Calls one function of a store with the context and args. Returns what accept
  makes of its value, which happens within the time limit too."
  [{:keys [scope store context told]} k ms accept & args]
  (let [f (or (store k) (refuse! scope (cannot k)))
        {:keys [value error]} (hooks/run-limited ms #(accept (apply f context args)))]
    (when error
      (let [reads? (#{:find :list} k)
            late? (:late (ex-data error))
            text (str "The store \"" scope "\" "
                      (if late?
                        (str "did not answer in " (quot ms 1000) " s."
                             (when-not reads? " It can still have done it, so look there before you try again."))
                        (str "failed: " (plain (or (ex-message error) (.getSimpleName (class error))) 300))))]
        (when (and reads? (compare-and-set! told false true))
          ((:notice! context) (str text " Work goes on with the facts on this computer.")))
        (throw (ex-info text {}))))
    value))

(defn- store [{:keys [scope] {:keys [with-prompts]} :store :as entry}]
  (let [quiet-until (atom 0)
        search (fn [ms words limit] (ask! entry :find ms (partial facts scope limit) words limit))]
    (cond-> {:find #(search hooks/limit-ms %1 %2)
             :list #(ask! entry :list hooks/limit-ms (partial facts scope %) %)
             :save #(ask! entry :save hooks/limit-ms (partial new-id scope) %)
             :correct #(ask! entry :correct hooks/limit-ms (partial new-id scope) %1 %2)
             :forget #(ask! entry :forget hooks/limit-ms (constantly nil) %)}
      with-prompts
      (assoc :for-prompt (fn [words limit]
                           (when (> (System/currentTimeMillis) @quiet-until)
                             (try (search prompt-limit-ms words limit)
                                  (catch clojure.lang.ExceptionInfo _
                                    (reset! quiet-until (+ (System/currentTimeMillis) pause-ms))
                                    nil))))))))

(defn stores
  "The stores of the hooks by name, each with the functions of a store. One with
  :with-prompts also has :for-prompt, which returns nil instead of failing. Without
  history nothing goes out, so each function refuses."
  [{:keys [context] {:keys [memory]} :hooks} no-history?]
  (into (sorted-map)
        (for [[scope functions] memory]
          [scope (if no-history?
                   (zipmap [:find :list :save :correct :forget]
                           (repeat (fn [& _] (refuse! scope "is not used in a chat without history."))))
                   (store {:scope scope :store functions :context context :told (atom false)}))])))
