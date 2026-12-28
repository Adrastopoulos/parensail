(ns parensail.commands
  "A command owns its handler, documentation and suggestions. The registry is
  a value, injected per console, with no global registration or project loading."
  (:require [clojure.string :as str]
            [parensail.mention :as mention])
  (:import [java.io PushbackReader StringReader]))

(defn registry [definitions direct?]
  (reduce
   (fn [items {:keys [name section help run repl?] :as command}]
     (when-not (and (string? name) (re-matches #"/[a-z][a-z0-9-]*" name)
                    (not (str/blank? section)) (not (str/blank? help)) (fn? run))
       (throw (ex-info (str "Invalid command: " name) {})))
     (when-not (contains? #{nil :idle :setting-idle :serial :inspect :setting} (:lane command))
       (throw (ex-info (str "Unknown execution policy for " name) {})))
     (when (contains? items name)
       (throw (ex-info (str "Duplicate command: " name) {})))
     (if (or (not direct?) repl?) (assoc items name command) items))
   (sorted-map) definitions))

(defn form?
  "Whether input is Clojure for the REPL, not a message."
  [input]
  (str/starts-with? (str/triml input) "("))

(defn unfinished?
  "Whether the forms in input still miss a closing delimiter."
  [input]
  (binding [*read-eval* false]
    (let [in (PushbackReader. (StringReader. input))]
      (try (loop [] (if (= ::end (read {:eof ::end :read-cond :allow} in)) false (recur)))
           ;; Text that the reader rejects for another reason gets its error from the REPL.
           (catch RuntimeException e (str/starts-with? (str (ex-message e)) "EOF while reading"))))))

(defn parse
  "The command of a line and its argument. A slash controls Parensail, an opening
  parenthesis runs Clojure, and anything else is a message without a command."
  [input]
  (let [line (str/trim input)]
    (cond
      (form? line) ["/repl" line]
      (#{"exit" "quit" "/exit" "/quit"} line) ["/exit"]
      (str/starts-with? line "/") (str/split line #"\s+" 2)
      :else [nil input])))

(defn help [registry topic]
  (if (str/blank? topic)
    (let [sections (group-by :section (vals registry))]
      (str/join "\n" (for [[section commands] (sort-by first sections)]
                       (format "%-9s %s" section (str/join "  " (map :name commands))))))
    (let [key (str "/" (str/replace-first (str/trim topic) #"^/" ""))]
      (if-let [{:keys [args help]} (get registry key)]
        (str key (when args (str " " args)) "  " help)
        (str "Unknown command: " key)))))

(defn matching [prefix values]
  (for [value values :when (str/starts-with? value prefix)] [value nil]))

(defn completions [registry input {:keys [files] :as options}]
  (if-let [{:keys [query]} (when files (mention/active input))]
    (mention/options query (files))
    (when (and (str/starts-with? input "/") (not (str/includes? input "\n")))
      (let [[command arg] (str/split input #"\s+" 2)]
        (if (nil? arg)
          (for [{:keys [name help required? pick? args]} (vals registry) :when (str/starts-with? name command)]
            (cond-> [name help]
              required? (conj {:required? true :label (str name " " args)})
              pick? (conj {:required? true})))
          (let [{:keys [suggest pick?]} (registry command)]
            (when suggest
              (cond->> (suggest (assoc options :registry registry) arg)
                pick? (map (fn [[value help]] [value help {:pick? true :replace-argument? true}]))))))))))

(defn dispatch!
  "Handlers run on the editor thread unless a command requests an inspection
  (cancellable read), serial work or an idle session. Only serial work is queued."
  [{:keys [registry busy? say inspect! start!] :as context} name arg]
  (if-let [{:keys [run lane required?]} (registry name)]
    (let [execute #(run context arg)]
      (cond
        (and required? (str/blank? arg)) (say (help registry name))
        (and busy? (or (= lane :idle) (and arg (= lane :setting-idle)))) (say "Session busy.")
        (= lane :inspect) (inspect! execute)
        (or (= lane :serial) (and arg (= lane :setting))) (start! execute)
        :else (execute)))
    (say (str "Unknown command: " name))))
