(ns parensail.commands
  "The functions that control the application, such as (model \"id\"). Each owns its
  code, help and suggestions. :run takes the context and plain arguments and
  returns data, and :show displays that data to the person. The registry is a
  value, injected per console, with no global registration or project loading."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.ui.mention :as mention])
  (:import [java.io PushbackReader Reader StringReader]))

(defn registry [definitions direct?]
  (reduce
   (fn [items {:keys [name section help run repl?] :as command}]
     (when-not (and (string? name) (re-matches #"[a-z][a-z0-9-]*" name)
                    (not (str/blank? section)) (not (str/blank? help)) (fn? run))
       (throw (ex-info (str "Invalid command: " name) {})))
     ;; :idle replaces what a turn uses, and :setting-idle does with arguments.
     ;; :setting with arguments waits for the end of the turn.
     (when-not (contains? #{nil :idle :setting-idle :setting :after} (:lane command))
       (throw (ex-info (str "Unknown execution policy for " name) {})))
     (when (contains? items name)
       (throw (ex-info (str "Duplicate command: " name) {})))
     (if (or (not direct?) repl?) (assoc items name command) items))
   (sorted-map) definitions))

(defn form?
  "Whether input is Clojure, not a message."
  [input]
  (str/starts-with? (str/triml input) "("))

(defn unfinished?
  "Whether the forms in input still miss a closing delimiter."
  [input]
  (binding [*read-eval* false]
    (let [end? (volatile! false)
          ;; The line break ends a last symbol, so only an open form reaches the end.
          text (StringReader. (str input "\n"))
          in (PushbackReader. (proxy [Reader] []
                                (read
                                  ([] (let [c (.read text)] (when (neg? c) (vreset! end? true)) c))
                                  ([buffer start length] (.read text buffer start length)))
                                (close [])))]
      (try (loop [] (if (= ::end (read {:eof ::end :read-cond :allow} in)) false (recur)))
           ;; Text that the reader rejects for another reason gets its error from the REPL.
           (catch RuntimeException _ @end?)))))

(defn parse
  "What a line is: a :form for an opening parenthesis, and otherwise a :message."
  [input]
  (let [line (str/trim input)]
    (cond
      (#{"exit" "quit"} line) [:form "(exit)"]
      (form? line) [:form line]
      :else [:message input])))

(defn quoted
  "Text as a Clojure string that keeps its line breaks readable."
  [text]
  (str "\"" (str/escape text {\\ "\\\\" \" "\\\""}) "\""))

(defn usage [{:keys [name args]}]
  (str "(" name (when args (str " " args)) ")"))

(defn help
  ([registry]
   (let [sections (group-by :section (vals registry))]
     (str/join "\n" (for [[section commands] (sort-by first sections)]
                      (format "%-9s %s" section (str/join "  " (map :name commands)))))))
  ([registry topic]
   (if-let [command (registry topic)]
     (str (usage command) "  " (:help command))
     (throw (ex-info (str "There is no page and no function " (pr-str topic) ". (help) lists them.") {})))))

(defn page?
  "Whether help is a page of the manual, in Markdown."
  [text]
  (str/starts-with? text "# "))

(defn run! [{:keys [registry] :as context} name args]
  (let [{:keys [run] :as command} (or (registry name) (throw (ex-info (str "Unknown function: " name) {})))]
    (try (apply run context args)
         (catch clojure.lang.ArityException _ (throw (ex-info (str "Usage: " (usage command)) {}))))))

(defn matching [prefix values]
  (for [value values :when (str/starts-with? (name value) prefix)] [value nil]))

(defn- names [registry prefix]
  (for [{:keys [name help args required? pick?] :as command} (vals registry) :when (str/starts-with? name prefix)]
    [name help (cond-> {:closed (str "(" name ")") :exact? (= name prefix) :needs? (boolean (or required? pick?))}
                 args (assoc :open (str "(" name " "))
                 required? (assoc :label (subs (usage command) 1 (dec (count (usage command))))))]))

(defn- arguments [registry options id part]
  (let [{:keys [suggest pick?]} (registry id)]
    (when suggest
      (for [[value help {:keys [label directory?]}] (suggest (assoc options :registry registry) (str/replace part #"\A[\":]" ""))
            :let [text (if (string? value) (quoted value) (pr-str value))]]
        [(if (keyword? value) (name value) (str value)) help
         (cond-> {:closed (str "(" id " " text ")") :pick? pick?}
           label (assoc :label label)
           directory? (assoc :open (str "(" id " " (subs text 0 (dec (count text))))))]))))

(defn completions
  "Rows of a value, a description and options. :closed is the line that a row
  stands for, and :open the line to continue typing from."
  [registry input {:keys [files] :as options}]
  (if-let [{:keys [query]} (when files (mention/active input))]
    (mention/options query (files))
    (when-not (str/includes? input "\n")
      (if-let [[_ prefix] (re-matches #"\s*\((?:app/)?([a-z][a-z0-9-]*)?" input)]
        (names registry (or prefix ""))
        (when-let [[_ id part] (re-matches #"\s*\((?:app/)?([a-z][a-z0-9-]*)\s+(.*)" input)]
          (when (or (= ":" part) (unfinished? input)) (arguments registry options id part)))))))
