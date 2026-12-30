(ns parensail.commands
  "What a line of the person is, and the commands that control the application, such as
  /model ID. Each command owns its code, help and suggestions. :run takes the context and plain arguments and
  returns data, and :show displays that data to the person. The registry is a
  value, injected per console, with no global registration or project loading.
  :args names the arguments: a word in capitals stands for a value, and another word is
  typed as it is. :rest is the position of the argument that takes the rest of the line,
  and :numbers has the positions where digits are a number."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [parensail.nearest :as nearest]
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
  "Whether input is Clojure."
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
  "What a line is, with its text: a :form after an opening parenthesis, a :command after a
  slash, a :shell line after an exclamation mark, which the text leaves out, and otherwise
  a :message. A first word with a second slash is a path, and so begins a message."
  [input]
  (let [line (str/trim input)]
    (cond
      (#{"exit" "quit"} line) [:command "/quit"]
      (form? line) [:form line]
      (str/starts-with? line "!") [:shell (str/trim (subs line 1))]
      (re-find #"\A/[^\s/]*(?:\s|\z)" line) [:command line]
      :else [:message input])))

(defn command? [input] (= :command (first (parse input))))

(def ^:private word-start
  "The first word of a text: in quotes, which can miss at the end, or up to a space."
  #"(?s)\A(?:\"((?:[^\"\\]++|\\.)*+)(?:\"|\z)|(\S+))\s*")

(defn- quoted?
  "Whether text is one word in quotes."
  [text]
  (boolean (re-matches #"(?s)\"(?:[^\"\\]++|\\.)*+\"" text)))

(defn- quoted [text]
  (str "\"" (str/escape text {\\ "\\\\" \" "\\\""}) "\""))

(defn- word
  "Text as one argument of a command."
  [text]
  (if (or (= "" text) (re-find #"[\s\"]" text)) (quoted text) text))

(defn line
  "The line that gives text to a command which takes the rest of its line."
  [name text]
  (str "/" name " " (if (str/starts-with? (str/triml text) "\"") (quoted text) text)))

(defn usage [{:keys [name args]}]
  (str "/" name (when args (str " " args))))

(defn- unknown! [registry name]
  (throw (ex-info (str "There is no command /" name "."
                       (when-let [near (nearest/nearest name (keys registry))] (str " Do you mean /" near "?"))
                       " /help lists all.") {})))

(defn call
  "The name and the arguments of a command line. Throws for a command that does not exist."
  [registry line]
  (let [[_ name text] (re-matches #"(?s)/(\S*)\s*(.*)" line)
        {:keys [numbers] rest-at :rest} (or (registry name) (unknown! registry name))]
    (loop [text text, args []]
      (let [at (count args)]
        (cond
          (= "" text) [name args]
          (and (= at rest-at) (not (quoted? text))) [name (conj args text)]
          :else (let [[found in-quotes bare] (re-find word-start text)]
                  (recur (subs text (count found))
                         (conj args (cond
                                      in-quotes (str/replace in-quotes #"(?s)\\(.)" "$1")
                                      (and (contains? numbers at) (re-matches #"\d{1,9}" bare)) (parse-long bare)
                                      :else bare)))))))))

(defn help
  ([registry]
   (let [sections (group-by :section (vals registry))]
     (str/join "\n" (for [[section commands] (sort-by first sections)]
                      (format "%-9s %s" section (str/join "  " (map #(str "/" (:name %)) commands)))))))
  ([registry topic]
   (if-let [command (registry topic)]
     (str (usage command) "  " (:help command))
     (throw (ex-info (str "There is no page and no command " (pr-str topic) ". /help lists them.") {})))))

(defn page?
  "Whether help is a page of the manual, in Markdown."
  [text]
  (str/starts-with? text "# "))

(defn run! [{:keys [registry] :as context} name args]
  (let [{:keys [run] :as command} (or (registry name) (throw (ex-info (str "Unknown command: " name) {})))]
    (try (apply run context args)
         (catch clojure.lang.ArityException _ (throw (ex-info (str "Usage: " (usage command)) {:argument true}))))))

(defn matching [prefix values]
  (for [value values :when (str/starts-with? (name value) prefix)] [value nil]))

(defn- names [registry prefix]
  (for [{:keys [name help args required? pick?] :as command} (vals registry) :when (str/starts-with? name prefix)]
    [name help (cond-> {:closed (str "/" name) :exact? (= name prefix) :needs? (boolean (or required? pick?))
                        :label (if required? (usage command) (str "/" name))}
                 args (assoc :open (str "/" name " ")))]))

(defn- arguments [registry options id part]
  (let [{:keys [suggest pick?]} (registry id)
        typed (str/replace part #"\A\"" "")]
    (when (and suggest (not (quoted? part)))
      ;; What is typed in full comes first, so that Enter takes it and no longer one.
      (sort-by (comp not :exact? peek)
               (for [[value help {:keys [label directory?]}] (suggest (assoc options :registry registry) typed)
                     :let [text (if (keyword? value) (name value) (str value))
                           closed (str "/" id " " (word text))]]
                 [text help
                  (cond-> {:closed closed :pick? pick? :exact? (= typed text)}
                    label (assoc :label label)
                    directory? (assoc :open (cond-> closed (str/ends-with? closed "\"") (subs 0 (dec (count closed))))))])))))

(defn completions
  "Rows of a value, a description and options. :closed is the line that a row
  stands for, and :open the line to continue typing from."
  [registry input {:keys [files] :as options}]
  (if-let [{:keys [query]} (when files (mention/active input))]
    (mention/options query (files))
    (when-not (str/includes? input "\n")
      (if-let [[_ prefix] (re-matches #"\s*/([a-z][a-z0-9-]*)?" input)]
        (names registry (or prefix ""))
        (when-let [[_ id part] (re-matches #"\s*/([a-z][a-z0-9-]*)\s+(.*)" input)]
          (arguments registry options id part))))))
