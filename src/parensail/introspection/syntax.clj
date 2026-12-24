(ns parensail.introspection.syntax
  "Finds definitions and uses in Clojure text with lexical scope. It evaluates
  no form, loads no namespace and expands no macro."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import [java.util.regex Matcher]))

(def ^:private lexemes
  "Every character belongs to a lexeme. The first pattern that matches wins."
  [[:space #"[\s,]++|;[^\n]*+"]
   [:string #"\"(?:[^\"\\]|\\.)*+\""]
   [:literal #"#\"(?:[^\"\\]|\\.)*+\"|\\.[^\s,;()\[\]{}\"\\@^`~]*+"]
   [:open #"#\(|#(?::[^\s{]*+)?\{|[(\[{]"]
   [:close #"[)\]}]"]
   [:discard #"#_"]
   [:meta #"#?\^"]
   [:prefix #"#'|~@|['`~@]|#[A-Za-z][^\s,;()\[\]{}\"\\@^`~]*+"]
   [:word #"[^\s,;()\[\]{}\"\\@^`~]++"]
   [:space #"."]])

(def ^:private lexeme (re-pattern (str "(?s)" (str/join "|" (map #(str "(" (second %) ")") lexemes)))))
(def ^:private containers {"(" :list "#(" :list "[" :vector "#{" :set})
(def ^:private prefixes {"'" :quote "`" :template "~" :unquote "~@" :unquote "@" :deref "#'" :var})

(defn- lexeme-kind [^Matcher m]
  (loop [i 0] (if (neg? (.start m (inc i))) (recur (inc i)) (first (nth lexemes i)))))

(defn- read-form
  "Returns the next form, ::close at a closing delimiter, or nil at the end."
  [^Matcher m]
  (when (.find m)
    (let [start (.start m), text (.group m), kind (lexeme-kind m)]
      (case kind
        :space (recur m)
        :discard (do (read-form m) (recur m))
        :close ::close
        :open (loop [children []]
                (let [form (read-form m)]
                  (if (map? form)
                    (recur (conj children form))
                    {:tag (containers text :map) :start start :children children
                     :end (if form (.end m) (.regionEnd m))})))
        :meta (let [hint (read-form m), form (read-form m)]
                (if (map? form) (update form :meta conj hint) form))
        :prefix (let [form (read-form m)]
                  (if (map? form)
                    {:tag (prefixes text :tagged) :start start :end (:end form) :children [form]}
                    form))
        {:tag (cond (not= :word kind) kind (str/starts-with? text ":") :keyword :else :symbol)
         :start start :end (.end m) :value text}))))

(defn- read-forms [text]
  (let [m (re-matcher lexeme text)]
    (loop [forms []]
      (let [form (read-form m)]
        (if form (recur (cond-> forms (map? form) (conj form))) forms)))))

(defn- text-value [{:keys [tag value]}]
  ;; A checkout can hold a draft that Clojure cannot load. It must not hide the other files.
  (when (= :string tag)
    (try (edn/read-string value) (catch RuntimeException _ nil))))

(defn- options [children]
  (into {} (map (fn [[k v]] [(:value k) v])) (partition 2 children)))

;; Definitions

(def ^:private definers
  #{"def" "defonce" "defn" "defn-" "defmacro" "defmulti" "defprotocol" "defrecord" "deftype"})

(defn- private? [head {:keys [meta]}]
  (or (= "defn-" head)
      (boolean (some #(or (= ":private" (:value %)) (= "true" (:value (get (options (:children %)) ":private"))))
                     meta))))

(defn- signatures [text head more]
  (when (#{"defn" "defn-" "defmacro" "defrecord" "deftype"} head)
    (let [[{:keys [tag] :as params} :as arities] (drop-while #(not (#{:vector :list} (:tag %))) more)]
      (for [{:keys [start end]} (if (= :vector tag) [params] (keep (comp first :children) arities))]
        (subs text start end)))))

(defn- introduced
  "The names that a definition creates. A record also has factory functions."
  [head name more]
  (into [name]
        (case head
          "defrecord" [(str "->" name) (str "map->" name)]
          "deftype" [(str "->" name)]
          "defprotocol" (keep #(when (= :list (:tag %)) (:value (first (:children %)))) more)
          nil)))

(defn- definition [text namespace {:keys [start end children]}]
  (let [[{head :value} {:keys [value] :as target} & more] children
        qualify #(str namespace "/" %)
        ;; A lone string after def is its value.
        doc (when (or (next more) (not= "def" head)) (text-value (first more)))]
    (when (and (definers head) (= :symbol (:tag target)))
      {:name (qualify value) :names (map qualify (introduced head value more)) :kind head
       :start start :end end :private? (private? head target) :arglists (signatures text head more) :doc doc
       ;; A command is a map, so its literal entries document it.
       :entries (update-vals (options (:children (first (filter #(= :map (:tag %)) more)))) text-value)})))

(defn- libraries [clauses]
  (for [{[{clause :value} & specs] :children} clauses
        :when (= ":require" clause)
        {:keys [tag children] :as spec} specs
        :let [[lib & more] (if (= :vector tag) children [spec])
              {alias ":as" refers ":refer" :as entries} (options more)]]
    {:lib lib :alias (:value (or alias (entries ":as-alias"))) :refers (:children refers)}))

(defn outline
  "Reads one file. Returns nil unless it starts with an ns form. The namespace is
  the first definition. Offsets are UTF-16 indices into the text."
  [text]
  (let [[{[{head :value} {:keys [value]} & clauses] :children :keys [start end]} :as forms] (read-forms text)]
    (when (and (= "ns" head) value)
      (let [libraries (libraries clauses)]
        {:name value :forms forms :libraries libraries
         :aliases (into {} (keep (fn [{:keys [lib alias]}] (when alias [alias (:value lib)]))) libraries)
         :refers (into {} (for [{:keys [lib refers]} libraries, {:keys [value]} refers]
                            [value (str (:value lib) "/" value)]))
         :definitions (into [{:name value :names [value] :kind "ns" :start start :end end :private? false
                              :doc (text-value (first clauses))}]
                            (keep #(definition text value %)) forms)}))))

;; Uses

(declare uses)

(defn- forms-uses [env forms]
  (into [] (mapcat #(uses env %)) forms))

(defn- reference [{:keys [locals resolve]} kind {:keys [value start]}]
  (when-let [target (when-not (contains? locals value) (resolve value))]
    [{:target target :kind kind :start start}]))

(defn- unscoped [env] (assoc env :locals #{}))

(defn- hints [env {:keys [meta]}]
  ;; Metadata can name a record class, which a local never shadows.
  (forms-uses (unscoped env) meta))

(defn- local-name [{:keys [value]}] (some->> value (re-find #"[^:/]+$")))

(defn- pattern-names [{:keys [tag children] :as pattern}]
  (case tag
    :symbol [(local-name pattern)]
    :vector (mapcat pattern-names children)
    :map (mapcat (fn [[{:keys [tag value] :as k} v]]
                   (cond
                     (= ":or" value) nil
                     (and (= :keyword tag) (= :vector (:tag v))) (map local-name (:children v))
                     (= :keyword tag) (pattern-names v)
                     :else (pattern-names k)))
                 (partition 2 children))
    nil))

(defn- bind [env pattern] (update env :locals into (pattern-names pattern)))

(defn- pattern-uses [env {:keys [tag children] :as pattern}]
  (into (hints env pattern)
        (case tag
          :vector (mapcat #(pattern-uses env %) children)
          :map (mapcat (fn [[{:keys [tag value] :as k} v]]
                         (cond
                           (= ":or" value) (forms-uses env (take-nth 2 (rest (:children v))))
                           (= :keyword tag) (pattern-uses env v)
                           :else (into (pattern-uses env k) (uses env v))))
                       (partition 2 children))
          nil)))

(defn- bindings
  "Returns the environment after sequential bindings, and the uses in them."
  [env children]
  (reduce (fn [[env found] [{:keys [tag value] :as pattern} init]]
            (cond
              (= ":let" value) (let [[env more] (bindings env (:children init))] [env (into found more)])
              (= :keyword tag) [env (into found (uses env init))]
              :else [(bind env pattern) (-> found (into (uses env init)) (into (pattern-uses env pattern)))]))
          [env []] (partition-all 2 children)))

(defn- arity-uses [env [params & body]]
  (into (pattern-uses env params) (forms-uses (bind env params) body)))

(defn- function-uses
  "Uses in [params] body or ([params] body)..., after any name, docstring or attributes."
  [env forms]
  (let [[{:keys [tag]} :as arities] (drop-while #(not (#{:vector :list} (:tag %))) forms)]
    (if (= :vector tag)
      (arity-uses env arities)
      (into [] (mapcat #(arity-uses env (:children %))) arities))))

(defn- method-uses [env forms]
  ;; An interface or protocol owns the method name, not this namespace.
  (into [] (mapcat (fn [{:keys [tag children] :as form}]
                     (if (= :list tag) (function-uses env (rest children)) (uses env form))))
        forms))

(defn- thread [last? {:keys [tag children] :as step}]
  (let [[f & args] (if (= :list tag) children [step])
        slot {:tag :literal}]
    {:tag :list :children (if last? (concat [f] args [slot]) (list* f slot args))}))

(defn- quoted-uses [{:keys [names]} form]
  ;; A quoted symbol is data. Only a full name identifies a definition.
  (for [{:keys [tag value start]} (tree-seq :children :children form)
        :let [target (when (= :symbol tag) (names value))]
        :when target]
    {:target target :kind "quoted" :start start}))

(defn- template-uses [env {:keys [tag children] :as form}]
  (case tag
    :unquote (forms-uses env children)
    :symbol (reference (unscoped env) "use" form)
    (into [] (mapcat #(template-uses env %)) children)))

(defn- list-uses [env [{head :value :as operator} & args]]
  (let [[a b & more] args]
    (case (when-not (contains? (:locals env) head) head)
      ("let" "loop" "for" "doseq" "dotimes" "with-open" "when-let" "when-some" "when-first")
      (let [[env found] (bindings env (:children a))] (into found (forms-uses env (rest args))))

      ("if-let" "if-some")
      (let [[bound found] (bindings env (:children a))]
        (-> found (into (uses bound b)) (into (forms-uses env more))))

      ("fn" "bound-fn") (function-uses (cond-> env (= :symbol (:tag a)) (bind a)) args)
      ("defn" "defn-" "defmacro") (into (hints env a) (function-uses env (rest args)))
      ("def" "defonce" "defmulti") (into (hints env a) (forms-uses env (rest args)))
      "defmethod" (into (forms-uses env [a b]) (function-uses env more))
      ("defrecord" "deftype") (into (pattern-uses env b) (method-uses (bind env b) more))
      ("reify" "proxy" "extend-type" "extend-protocol") (method-uses env args)
      "defprotocol" nil
      "letfn" (let [functions (map :children (:children a))
                    env (reduce bind env (map first functions))]
                (into (forms-uses env (rest args)) (mapcat #(function-uses env (rest %))) functions))
      ("as->" "catch") (into (uses env a) (forms-uses (bind env b) more))
      ;; Test constants of case are not evaluated.
      "case" (into (uses env a) (mapcat (fn [[test result]] (uses env (or result test))))
                   (partition-all 2 (rest args)))
      ("->" "some->" "doto") (into (uses env a) (forms-uses env (map #(thread false %) (rest args))))
      ("->>" "some->>") (into (uses env a) (forms-uses env (map #(thread true %) (rest args))))
      ("cond->" "cond->>") (into (uses env a)
                                 (mapcat (fn [[test step]] (forms-uses env [test (thread (= "cond->>" head) step)])))
                                 (partition 2 (rest args)))
      "declare" (into [] (mapcat #(reference (unscoped env) "declare" %)) args)
      "quote" (quoted-uses env a)
      "var" (reference (unscoped env) "var" a)
      (into (vec (reference env "call" operator)) (forms-uses env args)))))

(defn- uses [env {:keys [tag children] :as form}]
  (into (hints env form)
        (case tag
          :symbol (reference env "use" form)
          :list (if (= :symbol (:tag (first children))) (list-uses env children) (forms-uses env children))
          (:vector :map :set :deref :tagged :unquote) (forms-uses env children)
          :var (reference (unscoped env) "var" (first children))
          :quote (quoted-uses env (first children))
          :template (template-uses env (first children))
          nil)))

(defn- resolver [{:keys [name aliases refers]} names]
  (fn [symbol]
    (let [symbol (str/replace symbol #"(?<=.)\.$" "")   ; (Record. x) uses Record
          [_ prefix local] (re-matches #"([^/]+)/(.+)" symbol)]
      (names (cond
               prefix (str (aliases prefix prefix) "/" local)
               (refers symbol) (refers symbol)
               :else (str name "/" symbol))))))

(defn- library-uses [{:keys [libraries]} names]
  (for [{:keys [lib refers]} libraries
        [kind name {:keys [start]}] (cons ["require" (:value lib) lib]
                                          (for [{:keys [value] :as node} refers]
                                            ["refer" (str (:value lib) "/" value) node]))
        :let [target (names name)]
        :when target]
    {:target target :kind kind :start start}))

(defn- string-uses [form]
  ;; REPL functions and slash commands are registered and looked up by string.
  (for [{:keys [tag value start]} (tree-seq :children :children form)
        :let [[_ name] (when (= :string tag) (re-matches #"\"(/?[a-z][a-z0-9/!?-]*)\"" value))]
        :when name]
    {:target name :kind "string" :start start}))

(defn references
  "Uses in an outlined file, each with its :target, :kind, :start and enclosing
  definition :in. names maps every full name to the name of its definition."
  [{:keys [name definitions forms] :as file} names]
  (let [env {:locals #{} :names names :resolve (resolver file names)}
        owners (into {} (map (juxt :start :name)) definitions)]
    (into (mapv #(assoc % :in name) (library-uses file names))
          (for [{:keys [start] :as form} (rest forms)
                use (concat (uses env form) (string-uses form))]
            (assoc use :in (owners start name))))))
