(ns parensail.protocol.mcp.arguments
  "Compares the arguments of a call with the schema of its tool. What does not fit
  is answered with the signature of the tool and a call that fits."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [io.modelcontextprotocol.json McpJsonDefaults McpJsonMapper]
           [io.modelcontextprotocol.json.schema JsonSchemaValidator]
           [java.util Map]))

(defn- ->java ^Map [value]
  (let [^McpJsonMapper mapper (McpJsonDefaults/getMapper)]
    (.readValue mapper ^String (json/write-str value) ^Class Map)))

(defn- outside?
  "Whether a schema refers to another document. A server must not choose what is read here."
  [schema]
  (boolean (some #(and (map? %) (string? (% "$ref")) (not (str/starts-with? (% "$ref") "#"))) (tree-seq coll? seq schema))))

(defn- problems
  "What does not fit, or nil. Also nil if the validator cannot use the schema."
  [^Map schema arguments]
  (let [answer (.validate ^JsonSchemaValidator (McpJsonDefaults/getSchemaValidator) schema (->java arguments))]
    (when-not (.valid answer)
      (some-> (second (re-find #"(?s)^Validation failed: JSON schema validation errors: \[(.*)\]$" (str (.errorMessage answer))))
              ;; The path of the arguments themselves is empty.
              (str/replace #"(^|, ): " "$1")))))

;; A schema as a person or a model writes a call

(def ^:private nesting-limit 5)

(defn- resolved [root {reference "$ref" parts "allOf" :as schema}]
  (cond
    reference (get-in root (map #(-> % (str/replace "~1" "/") (str/replace "~0" "~")) (rest (str/split reference #"/"))))
    parts (apply merge-with (fn [a b] (cond (and (map? a) (map? b)) (merge a b) (and (vector? a) (vector? b)) (into a b) :else b))
                 (dissoc schema "allOf") (map #(resolved root %) parts))
    :else schema))

(defn- shown-key [k] (if (re-matches #"[A-Za-z_$][\w$.-]*" k) (keyword k) k))

(defn- shown [value]
  (pr-str (walk/postwalk #(if (map? %) (update-keys % (fn [k] (if (string? k) (shown-key k) k))) %) value)))

(defn- shape
  "left counts down the parts that this can still describe, because a schema can
  refer to itself in many places."
  [root schema depth left]
  (let [{:strs [type enum const anyOf oneOf properties required items pattern format]} (resolved root schema)
        more #(shape root % (inc depth) left)
        entry (fn [[k v]] (str (shown (shown-key k)) " " (more v)))
        named (set required)]
    (cond
      (or (> depth nesting-limit) (neg? (vswap! left dec))) "…"
      const (pr-str const)
      enum (str (str/join "|" (map pr-str (take 12 enum))) (when (next (drop 11 enum)) "|…"))
      (or anyOf oneOf) (str/join " | " (distinct (map more (or anyOf oneOf))))
      properties (let [{needed true optional false} (group-by (comp boolean named key) properties)]
                   (str "{" (str/join ", " (map entry needed))
                        (when (seq optional) (str (when (seq needed) ", ") "optional: " (str/join ", " (map entry optional)))) "}"))
      items (str "[" (more items) " …]")
      (vector? type) (str/join " | " type)
      pattern (str "string like " pattern)
      format (str type " (" format ")")
      :else (case type "object" "map" "array" "vector" nil "any" type))))

(def ^:private formats
  {"date" "2026-01-31" "date-time" "2026-01-31T12:00:00Z" "time" "12:00:00Z" "uri" "https://example.org" "url" "https://example.org"
   "email" "name@example.org" "uuid" "123e4567-e89b-12d3-a456-426614174000"})

(defn- example
  "A value with only what the schema requires."
  [root schema depth]
  (let [{:strs [type enum const default examples anyOf oneOf properties required items minimum minLength format]} (resolved root schema)
        more #(example root % (inc depth))
        type (if (vector? type) (first (remove #{"null"} type)) type)]
    (cond
      (> depth nesting-limit) nil
      const const
      (seq examples) (first examples)
      (some? default) default
      enum (first enum)
      (or anyOf oneOf) (more (first (remove #(= "null" (get % "type")) (or anyOf oneOf))))
      (or properties (= "object" type)) (into {} (for [k required] [k (more (get properties k))]))
      (= "array" type) (if items [(more items)] [])
      (= "integer" type) (long (Math/ceil (or minimum 1)))
      (= "number" type) (or minimum 1)
      (= "boolean" type) true
      (= "null" type) nil
      :else (let [text (formats format "text")] (str text (str/join (repeat (- (or minLength 0) (count text)) "x")))))))

(defn- fitting
  "Arguments that fit, with as much of the given ones as possible, or nil."
  [schema java-schema given]
  (let [fits? #(nil? (problems java-schema %))
        start (example schema schema 0)
        near (reduce (fn [found [k v]]
                       (let [better (assoc found k v)]
                         (if (and (contains? (get schema "properties") k)
                                  (or (fits? better) (and (not (fits? found)) (nil? (problems (doto (->java schema) (.put "required" [k])) {k v})))))
                           better
                           found)))
                     start given)]
    (when (fits? near) near)))

(def ^:private signature-limit "Characters." 2000)
(def ^:private parts-limit 300)

(defn problem
  "Why arguments, a map with string keys, do not fit a tool, with what fits. Nil if
  they fit, or if the schema does not tell."
  [server {:keys [name input-schema]} arguments]
  (let [schema (json/read-str (json/write-str input-schema))]
    (when (and (map? schema) (= "object" (schema "type")) (not (outside? schema)))
      (let [java-schema (->java schema)]
        (when-let [found (and (.valid (.validateSchema ^JsonSchemaValidator (McpJsonDefaults/getSchemaValidator) java-schema))
                              (problems java-schema arguments))]
          (let [call #(str "(mcp/call " (pr-str server) " " (pr-str name) " " % ")")
                signature (shape schema schema 0 (volatile! parts-limit))
                right (fitting schema java-schema arguments)]
            (str "Not called. The arguments do not fit: " found
                 "\nSignature: " (call (if (> (count signature) signature-limit)
                                         (str (subs signature 0 signature-limit) "… The rest is in (mcp/tools server tool).")
                                         signature))
                 (when right (str "\nExample: " (call (shown right)))))))))))
