(ns parensail.builtins
  "Discover bundled commands at compile time, not in the user's working tree.
  One file per command: commands/<section>/<command>.clj defines `command`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defmacro ^:private bundled []
  ;; Test roots and other classpath entries can have a commands/ directory
  ;; too. Resolve siblings of this library, never the first directory match.
  (let [origin (io/file (io/resource "parensail/builtins.clj"))
        root (io/file (.getParentFile origin) "commands")
        specs (for [file (sort (file-seq root))
                    :when (.isFile file)
                    :let [path (str (.relativize (.toPath root) (.toPath file)))
                          [_ section id] (re-matches #"([a-z]+)/([a-z][a-z0-9_]*)\.clj" path)]
                    :when id
                    :let [id (str/replace id "_" "-")
                          lib (symbol (str "parensail.commands." section "." id))]]
                {:lib lib :name (str "/" id) :section (str/capitalize section)})]
    (when (empty? specs) (throw (ex-info "No bundled commands found." {})))
    ;; The expansion is just ordinary requires and var references. This also
    ;; tells the Clojure compiler which namespaces to include in the installed jar.
    (doseq [{:keys [lib]} specs] (require lib))
    `(do
       (require ~@(for [{:keys [lib]} specs] (list 'quote lib)))
       [~@(for [{:keys [lib name section]} specs]
            `(assoc ~(symbol (str lib) "command") :name ~name :section ~section))])))

(def all (bundled))
