;; An example for :hooks-file. It adds the store "shared" to the memory: a Hindsight server
;; that a team uses together. Name the server in config.edn, for example
;; :mcp {:hindsight {:url "https://memory.example.org/mcp" :token-env "MEMORY_TOKEN"}}
;; For another product, change the functions. The last value of the file is the map of hooks.
;;
;; Each function gets the map that hooks.clj explains, and then its arguments. :find gets
;; words and a limit, and :list a limit. Both return facts: {:id … :text … :sources …}.
;; :save gets a fact, and :correct an ID and a fact. Both return the new ID, if there is one.
;; :forget gets an ID. Only :find is required.
;;
;; The store gets a fact only with (memory/save "…" {:scope "shared"}), and the words of
;; each (memory/find "words"). With :with-prompts true it also gets each prompt. It has 10
;; seconds to answer, and 3 before a prompt. With --no-history it gets nothing.
(require '[clojure.data.json :as json]
         '[clojure.string :as str])

(defn call
  "The answer of a tool as a map. This server can report an error in a normal answer."
  [{:keys [mcp]} tool arguments]
  (let [{:keys [content structured-content error?]} (mcp "hindsight" tool arguments)
        text (str/join "\n" (keep :text content))
        {:keys [error status message] :as answer} (when-not error? (or structured-content (json/read-str text :key-fn keyword)))]
    (when-let [problem (cond error? text error error (= "error" status) message)]
      (throw (ex-info problem {})))
    answer))

(defn fact [{:keys [id text context mentioned_at]}]
  {:id id :text text :sources (remove str/blank? [context (some-> mentioned_at (subs 0 10))])})

(defn find-facts [context words limit]
  ;; The server also has conclusions that it draws itself. Nobody can remove those.
  (->> (call context "recall" {:query words :types ["world" "experience"] :budget "low" :max_tokens 1000})
       :results (take limit) (map fact)))

(defn list-facts [context limit]
  (->> (call context "list_memories" {:limit limit})
       :items (filter #(= "valid" (:state % "valid"))) (map fact)))

(defn save! [context {:keys [text sources]}]
  ;; The server takes the text apart later, so there is no ID yet.
  (call context "retain" {:content text
                          :context (str/join ", " (cons "Saved with Parensail" sources))})
  nil)

(defn forget! [context id]
  (call context "invalidate_memory" {:memory_id id :reason "Removed with Parensail"}))

(defn correct! [context id fact]
  (save! context fact)
  (try (forget! context id)
       (catch Exception e
         (throw (ex-info (str "The new fact is saved, but the old one is still there. " (ex-message e)) {} e)))))

{:memory {"shared" {:find find-facts
                    :list list-facts
                    :save save!
                    :correct correct!
                    :forget forget!
                    ;; true sends each of your prompts there and adds matching facts to it.
                    :with-prompts false}}}
