(ns parensail.agent.introspection
  "Source, references and documentation of the running application. The text comes
  from the release that this process started, never from the session workspace."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.agent.controls :as controls]
            [parensail.agent.introspection.syntax :as syntax]
            [parensail.ui.page :as page])
  (:import [clojure.lang RT]
           [java.net JarURLConnection URL]
           [java.nio.file FileVisitOption Files LinkOption Path]
           [java.util Arrays]))

(def ^:private output-limit 12000)
(def ^:private entry-limit 100)   ; The worker prints at most 100 items of a collection.
(def ^:private registry "parensail.builtins/all")

(defn snapshot
  "Reads the application files below a source root, as a sorted map from the path in
  a checkout to text. install.sh stores this value in the JAR."
  [root]
  (let [root (.toPath (io/file root))
        links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])]
    (with-open [paths (Files/walk (.resolve root "parensail") (make-array FileVisitOption 0))]
      (into (sorted-map)
            (for [^Path path (iterator-seq (.iterator paths))
                  :when (and (str/ends-with? (str path) ".clj") (Files/isRegularFile path links))]
              [(str "src/" (.relativize root path)) (slurp (.toFile path))])))))

(defn release
  "Returns a delay of the files that a class loader provides, or nil without any.
  A checkout is read now, because a later edit is not the running code and a
  worker can write there. An installed JAR is opened now and read on demand, so
  another installation does not replace the answer."
  [loader]
  (let [^URL checkout (io/resource "parensail/agent/introspection.clj" loader)
        ^URL packaged (io/resource "parensail/sources.edn" loader)]
    (cond
      (and checkout (= "file" (.getProtocol checkout)))
      (let [files (snapshot (-> (io/file checkout) .getParentFile .getParentFile .getParentFile))] (delay files))

      (and packaged (= "jar" (.getProtocol packaged)))
      (let [^JarURLConnection connection (.openConnection packaged)
            jar (.getJarFile connection)
            entry (.getJarEntry connection)]
        (delay (with-open [in (.getInputStream jar entry)] (edn/read-string (slurp in))))))))

(defn- line-starts ^ints [^String text]
  (int-array (cons 0 (keep-indexed (fn [i c] (when (= \newline c) (inc i))) text))))

(defn- position [^ints starts offset]
  (let [found (Arrays/binarySearch starts (int offset))
        line (if (neg? found) (- (- found) 2) found)]
    {:line (inc line) :column (inc (- offset (aget starts line)))}))

(defn- namespace-path [name]
  (str "src/" (-> name (str/replace "-" "_") (str/replace "." "/")) ".clj"))

(defn- command-name [name]
  (when-let [[_ id] (re-matches #"parensail\.commands\.[a-z]+\.([a-z0-9-]+)/command" name)] (str "app/" id)))

(defn- describe [path text starts {:keys [name kind start end private? arglists doc entries]}]
  (let [command (command-name name)
        {args ":args" help ":help"} entries]
    (cond-> {:name name :kind kind :path path :line (:line (position starts start))
             :end-line (:line (position starts (dec end))) :source (subs text start end)}
      private? (assoc :private? true)
      (seq arglists) (assoc :arglists (vec arglists))
      doc (assoc :doc doc)
      command (assoc :command command :usage (controls/usage command args))
      (and command help) (assoc :help help))))

(defn- clip [text]
  (let [line (str/trim (first (str/split-lines text)))]
    (if (> (count line) 160) (str (subs line 0 159) "…") line)))

(defn- line-text [^String text ^ints starts line]
  (subs text (aget starts (dec line)) (if (< line (alength starts)) (aget starts line) (count text))))

(defn- index [files]
  (let [units (for [[path text] files
                    :let [{:keys [name] :as unit} (syntax/outline text)]
                    :when (and unit (= path (namespace-path name)))]
                (assoc unit :path path :text text :starts (line-starts text)))
        names (into {} (for [{:keys [definitions]} units, {:keys [name names]} definitions, alias names] [alias name]))
        definitions (into (sorted-map)
                          (for [{:keys [path text starts definitions]} units, definition definitions]
                            [(:name definition) (describe path text starts definition)]))
        uses (for [{:keys [path text starts] :as unit} units
                   {:keys [target kind start in]} (sort-by :start (syntax/references unit names))
                   :let [{:keys [line column]} (position starts start)]]
               [target {:path path :line line :column column :in in :kind kind :text (clip (line-text text starts line))}])]
    {:definitions definitions
     :names (into names (keep (fn [name] (when-let [command (command-name name)] [command name]))) (keys definitions))
     :uses (update-vals (group-by first uses) #(mapv second %))}))

(def ^:private running (release (RT/baseLoader)))
(defn files
  "A delay of the source files of the running release by path."
  []
  running)

(def ^:private application
  (delay (when-not running (throw (ex-info "This build has no packaged source." {})))
         (index @running)))

(defn- checked-name [name]
  (cond
    (symbol? name) (str name)
    (and (string? name) (<= 1 (count name) 256)) name
    :else (throw (ex-info "Use an exact name as a string, such as \"parensail.ui.editor/create\"." {:argument true}))))

(defn- find-definition [name]
  (let [{:keys [names definitions]} @application]
    (some-> (names name) definitions)))

(defn- unknown [name]
  (let [{:keys [names definitions]} @application
        last-part #(peek (str/split % #"[/.]"))
        suffix (str "." name)
        namespace (get definitions (first (str/split name #"/")))
        ;; List names that lack only the leading namespace segments first.
        similar (->> (keys names) (filter #(= (last-part name) (last-part %)))
                     (sort-by (juxt #(not (str/ends-with? % suffix)) identity)) (take 5))]
    (ex-info (str "No Parensail definition is named " (pr-str name) ". Use the full namespace, in a string. "
                  (if (seq similar)
                    (str "Definitions with the same last part: " (str/join ", " (map pr-str similar)) ".")
                    (str "To list names, use (self/doc" (when namespace (str " " (pr-str (:name namespace)))) ").")))
             {})))

(defn source
  "Returns one definition of the running release: its full :name, :path in a checkout,
  :line and exact, complete :source. A namespace name gives its ns form, and
  \"app/model\" gives the definition behind that function."
  [name]
  (let [name (checked-name name)]
    (or (find-definition name) (throw (unknown name)))))

(defn source-page
  "Bounds the :source of a definition to one worker result, from a UTF-16 offset."
  [definition offset]
  (let [{:keys [text] :as window} (page/window (:source definition) offset)]
    (merge (select-keys definition [:name :kind :path :line :end-line]) {:source text} (dissoc window :text))))

(defn- entries-page [result key entries offset]
  (when-not (and (integer? offset) (<= 0 offset (count entries)))
    (throw (ex-info "Use the :next value of the previous page as the offset." {:argument true})))
  (let [fits (->> (subvec entries offset)
                  (reductions #(+ %1 1 (count (pr-str %2))) 0)
                  rest (take entry-limit) (take-while #(<= % output-limit)) count)
        end (+ offset fits)]
    (cond-> (assoc result key (subvec entries offset end) :total (count entries))
      (< end (count entries)) (assoc :next end))))

(defn- source-operation [functions name offset]
  (let [name (checked-name name)]
    (when (and (contains? (functions) name) (not (find-definition name)))
      (throw (ex-info (str (pr-str name) " is a REPL function, not a definition. (self/references " (pr-str name)
                           ") shows where Parensail registers it.") {})))
    (source-page (source name) offset)))

(defn- references [functions name offset]
  (let [name (checked-name name)
        {:keys [uses definitions]} @application
        {:keys [command] :as definition} (find-definition name)
        {:keys [path line source]} (definitions registry)]
    (when-not (or definition (contains? (functions) name)) (throw (unknown name)))
    (entries-page {:name (:name definition name)
                   :analysis (str "Inferred from the source text with lexical scope, not semantic LSP results."
                                  " Macro expansions and names built at run time are absent.")}
                  :references
                  (cond-> (vec (uses (:name definition name)))
                    command (into (uses command))
                    ;; The registry macro finds commands by file, so no source text names them.
                    (and command line) (conj {:path path :line line :column 1 :in registry :kind "registry"
                                              :text (clip source)}))
                  offset)))

(defn- documentation [functions name offset]
  (let [name (checked-name name)
        {:keys [kind path] :as definition} (find-definition name)
        function (get (functions) name)
        definitions (vals (:definitions @application))]
    (cond
      (= "parensail" name)
      (entries-page {:name name} :namespaces
                    (vec (for [{:keys [name kind doc]} definitions :when (= "ns" kind)]
                           (cond-> {:name name} doc (assoc :doc (clip doc)))))
                    offset)

      (= "ns" kind)
      (entries-page (dissoc definition :source) :definitions
                    (->> definitions
                         (filter #(and (= path (:path %)) (not= "ns" (:kind %))))
                         (sort-by :line)
                         (mapv #(select-keys % [:name :kind :line])))
                    offset)

      (not (or function definition)) (throw (unknown name))
      (not= 0 offset) (throw (ex-info "This documentation has one page. Omit the offset." {}))
      function {:name name :kind "REPL function" :usage (:usage function)}
      :else (dissoc definition :source))))

(defn operations
  "REPL functions that describe the running application. functions returns the
  REPL functions of the session by name, each with its :usage."
  [functions]
  {"self/source"
   {:usage (str "(self/source \"parensail.ui.editor/create\" [offset]) exact :source, :path and :line of a definition, private"
                " or public, a namespace's ns form or a function such as \"app/model\" in the running release, not the workspace."
                " If there is a :next, pass it as offset.")
    :invoke (fn
              ([name] (source-operation functions name 0))
              ([name offset] (source-operation functions name offset)))}
   "self/references"
   {:usage (str "(self/references name [offset]) uses of a definition, namespace or REPL function in"
                " Parensail, by :path, :line and enclosing :in. Inferred from text: confirm with LSP before a rename.")
    :invoke (fn
              ([name] (references functions name 0))
              ([name offset] (references functions name offset)))}
   "self/doc"
   {:usage (str "(self/doc) lists Parensail namespaces. (self/doc name [offset]) documents a definition or REPL function,"
                " or lists the definitions of a namespace.")
    :invoke (fn
              ([] (documentation functions "parensail" 0))
              ([name] (documentation functions name 0))
              ([name offset] (documentation functions name offset)))}})
