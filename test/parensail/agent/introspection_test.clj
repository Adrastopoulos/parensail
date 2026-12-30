(ns parensail.agent.introspection-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.introspection :as introspection]
            [parensail.main]
            [parensail.repl.host :as repl])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.io StringReader]
           [java.net URL URLClassLoader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.jar JarEntry JarOutputStream]))

(def ^:private worker-limit 16384)

(def ^:private functions
  {"project/run" {:usage "(project/run command & args) runs offline"} "sh" {:usage "(sh command & args)"}})

(def ^:private operations (introspection/operations (constantly functions)))

(defn- call [op & args] (apply (get-in operations [op :invoke]) args))

(defn- failure [op & args]
  (try (apply call op args) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- pages [op key name]
  (loop [offset 0, found []]
    (let [{:keys [next] :as page} (call op name offset)
          found (conj found (get page key))]
      (is (<= (count (pr-str page)) worker-limit))
      (if next (recur next found) found))))

(defn- with-application
  "Runs f with a release that has only these files."
  [files f]
  (with-redefs-fn {#'introspection/application (delay (#'introspection/index files))} f))

(defn- with-directory [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "introspection" (make-array FileAttribute 0))))]
    (try (f root)
         (finally (run! #(Files/deleteIfExists (.toPath %)) (reverse (file-seq root)))))))

(defn- compiled-definitions []
  (for [ns (all-ns) :when (str/starts-with? (str ns) "parensail.")
        [sym v] (ns-interns ns)
        :let [{:keys [line file private]} (meta v)]
        ;; Test helpers share the prefix, but are not application code.
        :when (and line (.isFile (io/file "src" file)))]
    {:ns ns :sym sym :file file :line line :private? (boolean private)}))

(defn- form-at
  "The text of the form that starts on a line, as Clojure's own reader delimits it."
  [ns file line]
  (let [text (str/join "\n" (drop (dec line) (str/split-lines (slurp (io/resource file)))))]
    (binding [*ns* ns, *read-eval* false]
      (second (read+string (LineNumberingPushbackReader. (StringReader. text)))))))

(deftest source-matches-what-clojure-compiled-for-every-public-and-private-definition
  (let [compiled (compiled-definitions)]
    (is (< 500 (count compiled)))
    (is (some :private? compiled))
    (doseq [{:keys [ns sym file line private?]} compiled
            ;; A record owns its factory functions.
            :let [name (str ns "/" (str/replace (str sym) #"^(map)?->(?=[A-Z])" ""))
                  definition (introspection/source (str ns "/" sym))]]
      (is (= {:name name :path (str "src/" file) :line line :private? private? :source (form-at ns file line)}
             (assoc (select-keys definition [:name :path :line :source])
                    :private? (boolean (:private? definition))))))))

(deftest aliases-var-references-and-registered-commands-lead-to-their-callers
  (let [uses (fn [name] (set (map (juxt :path :in :kind) (:references (call "self/references" name)))))]
    (is (contains? (uses "parensail.ui.client/functions")
                   ["src/parensail/commands/access/tools.clj" "parensail.commands.access.tools/command" "call"]))
    ;; The terminal process loads this namespace only on demand, by a quoted name.
    (is (= #{["src/parensail/launch.clj" "parensail.launch/work" "quoted"]} (uses "parensail.protocol.acp/serve!")))
    (is (contains? (uses "app/exit") ["src/parensail/builtins.clj" "parensail.builtins/all" "registry"]))
    (is (= (uses "app/exit") (uses "parensail.commands.session.exit/command")))
    (is (contains? (uses "project/run")
                   ["src/parensail/capabilities.clj" "parensail.capabilities/operations" "string"]))))

(deftest references-follow-lexical-scope-and-ignore-text-that-is-not-code
  (with-application
    {"src/parensail/a.clj"
     "(ns parensail.a)
(defn- target [x] x)
(defn close [] nil)
(defrecord Job [id])"
     "src/parensail/b_c.clj"
     "(ns parensail.b-c
  (:require [parensail.a :as a :refer [close]]))
(def table {:run
            a/target})
(defn shadow [close {:keys [a/target] :or {target (a/target 1)}}] (close target))
(defn stream [x] (reify java.io.Closeable (close [_] (a/target x))))
(defn nested [x] (let [close close] (close)) (cond-> x true (as-> close (close close))))
(defn text [] ; a/target
  [\"(a/target)\" \\( \\\" #\"\\\"(a/target\" #_(a/target 1) '(close) (case 1 close 2)])
(defmacro emit [x] `(a/target ~(close) ~x))
(def handle #'a/target)
(defn job [] (map #(a/->Job %) [1]))"}
    (fn []
      (let [uses (fn [name] (mapv (juxt :line :column :in :kind) (:references (call "self/references" name))))]
        (is (= [[4 13 "parensail.b-c/table" "use"]
                [5 52 "parensail.b-c/shadow" "call"]
                [6 55 "parensail.b-c/stream" "call"]
                [10 22 "parensail.b-c/emit" "use"]
                [11 15 "parensail.b-c/handle" "var"]]
               (uses "parensail.a/target")))
        (is (= [[2 40 "parensail.b-c" "refer"]
                [7 30 "parensail.b-c/nested" "use"]
                [10 33 "parensail.b-c/emit" "call"]]
               (uses "parensail.a/close")))
        (is (= [[12 21 "parensail.b-c/job" "call"]] (uses "parensail.a/Job") (uses "parensail.a/->Job")))
        (is (= [[2 14 "parensail.b-c" "require"]] (uses "parensail.a")))))))

(deftest documentation-covers-definitions-commands-repl-functions-and-namespace-contents
  (let [{:keys [arglists doc path line source]} (call "self/doc" "parensail.agent.introspection/source-page")]
    (is (= [["[definition offset]"] (:doc (meta #'introspection/source-page)) "src/parensail/agent/introspection.clj"
            (:line (meta #'introspection/source-page)) nil]
           [arglists doc path line source])))
  (is (= ["app/cd" "(app/cd dir)" "parensail.commands.session.cd/command"]
         ((juxt :command :usage :name) (call "self/doc" "app/cd"))))
  (is (= (get-in functions ["project/run" :usage]) (:usage (call "self/doc" "project/run"))))
  (is (= (:usage (functions "sh")) (:usage (call "self/doc" "sh"))))
  (is (contains? (set (map :name (:definitions (call "self/doc" "parensail.agent.introspection"))))
                 "parensail.agent.introspection/release"))
  (let [namespaces (set (map :name (apply concat (pages "self/doc" :namespaces "parensail"))))]
    (is (every? namespaces ["parensail.main" "parensail.protocol.acp" "parensail.commands.models.model"]))
    (is (= (first (pages "self/doc" :namespaces "parensail")) (:namespaces (call "self/doc"))))))

(deftest long-results-continue-without-a-gap-inside-the-worker-limit
  (let [long-source (str "(def text\n  \"" (str/join "\n" (repeat 9000 "a\\\\b 𝄞")) "\")")
        calls (str/join "\n" (map #(format "(defn f%s [] (target \"%s\"))" % (apply str (repeat (mod % 200) "é"))) (range 450)))]
    (with-application
      {"src/parensail/big.clj" (str "(ns parensail.big)\n(defn target [x] x)\n" long-source "\n" calls)}
      (fn []
        (is (= long-source (:source (introspection/source "parensail.big/text"))
               (str/join (pages "self/source" :source "parensail.big/text"))))
        (let [references (pages "self/references" :references "parensail.big/target")]
          (is (every? #(<= 1 (count %) 100) references))
          (is (= (map #(str "parensail.big/f" %) (range 450)) (map :in (apply concat references)))))
        (is (= 452 (count (apply concat (pages "self/doc" :definitions "parensail.big")))))
        (doseq [offset [-1 451 1.5 "1" nil]]
          (is (failure "self/references" "parensail.big/target" offset))
          (is (failure "self/source" "parensail.big/target" (if (= 451 offset) 9999 offset))))))))

(deftest unknown-names-are-refused-with-exact-alternatives
  (doseq [name ["create" "editor/create"]]
    (is (str/includes? (failure "self/source" name) "\"parensail.ui.editor/create\"")))
  (is (str/includes? (failure "self/source" "parensail.ui.editor/no-such-thing") "(self/doc \"parensail.ui.editor\")"))
  (is (str/includes? (failure "self/doc" "no-such-thing") "(self/doc)"))
  (is (str/includes? (failure "self/source" "project/run") "(self/references \"project/run\")"))
  (doseq [name [nil 1 {} "" "../deps.edn" "/etc/passwd" "src/parensail/main.clj" "clojure.core/map"
                (apply str (repeat 5000 "x"))]
          op ["self/source" "self/references" "self/doc"]]
    (let [message (failure op name)]
      (is message (pr-str op name))
      (is (< (count message) 1000)))))

(deftest a-worker-calls-the-functions-by-name
  (with-open [worker (repl/start "." {:operations operations})]
    (let [run #(edn/read-string (repl/run! worker "eval" %))]
      (is (= (:source (introspection/source "parensail.ui.editor/create"))
             (run "(loop [text \"\" offset 0]
                     (let [{:keys [source next]} (self/source \"parensail.ui.editor/create\" offset)]
                       (if next (recur (str text source) next) (str text source))))")))
      (is (= (:total (call "self/references" "parensail.ui.editor/create"))
             (run "(:total (self/references \"parensail.ui.editor/create\"))")))
      (is (= "(app/cd dir)" (run "(:usage (self/doc \"app/cd\"))"))))))

(defn- jar! [file text]
  (with-open [out (JarOutputStream. (io/output-stream file))]
    (.putNextEntry out (JarEntry. "parensail/sources.edn"))
    (.write out (.getBytes ^String text "UTF-8")))
  file)

(defn- release [file]
  (with-open [loader (URLClassLoader. (into-array URL [(io/as-url file)]) nil)]
    (introspection/release loader)))

(deftest a-release-keeps-the-text-it-started-with-and-reads-only-its-own-files
  (with-directory
    (fn [root]
      (let [source (io/file root "src/parensail/agent/introspection.clj")
            outside (io/file root "secret.clj")
            started {"src/parensail/agent/introspection.clj" "(ns parensail.agent.introspection) ; é"}
            jar (io/file root "app.jar")]
        (io/make-parents source)
        (spit source (first (vals started)))
        (spit outside "(ns parensail.secret)")
        (spit (io/file root "src/parensail/notes.txt") "not code")
        (Files/createSymbolicLink (.toPath (io/file root "src/parensail/secret.clj")) (.toPath outside)
                                  (make-array FileAttribute 0))
        (let [checkout (release (io/file root "src"))
              installed (release (jar! jar (pr-str (introspection/snapshot (io/file root "src")))))]
          ;; An edit, or another installation at the same path, describes the next process.
          (spit source "(ns parensail.agent.introspection) (def edited 1)")
          (.delete jar)
          (jar! jar (pr-str (introspection/snapshot (io/file root "src"))))
          (is (= started @checkout @installed)))
        (is (nil? (release (io/file root "empty"))))))))

(deftest a-file-that-does-not-declare-its-own-namespace-is-not-application-code
  (with-application
    {"src/parensail/key.clj" "-----BEGIN KEY----- (def key \"private\")"
     "src/parensail/other.clj" "(ns parensail.else) (def key \"private\")"
     "src/parensail/ui/draft.clj" "(ns parensail.ui.draft) (def broken \"\\d\" [(let [x"
     "src/parensail/good.clj" "(ns parensail.good) (def value 1)"}
    (fn []
      (is (= ["parensail.good" "parensail.ui.draft"] (map :name (:namespaces (call "self/doc")))))
      (is (= "(def value 1)" (:source (introspection/source "parensail.good/value")))))))
