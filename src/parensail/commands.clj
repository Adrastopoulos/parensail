(ns parensail.commands
  "A command owns its handler, documentation and suggestions. The registry is
  a value, injected per console, with no global registration or project loading."
  (:require [clojure.string :as str]
            [parensail.mention :as mention]))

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

(defn parse [input]
  (let [line (str/trim input)]
    (cond
      (#{"exit" "quit" "/exit" "/quit"} line) ["/exit"]
      (str/starts-with? line "/") (str/split line #"\s+" 2)
      :else [nil input])))

(defn- menu [registry pending]
  (remove #(and (:approval? %) (not pending)) (vals registry)))

(defn help [registry topic]
  (if (str/blank? topic)
    (let [sections (group-by :section (menu registry false))]
      (str/join "\n" (for [[section commands] (sort-by first sections)]
                       (format "%-9s %s" section (str/join "  " (map :name commands))))))
    (let [key (str "/" (str/replace-first (str/trim topic) #"^/" ""))]
      (if-let [{:keys [args help]} (get registry key)]
        (str key (when args (str " " args)) "  " help)
        (str "Unknown command: " key)))))

(defn matching [prefix values]
  (for [value values :when (str/starts-with? value prefix)] [value nil]))

(defn completions [registry input {:keys [pending files] :as options}]
  (if-let [{:keys [query]} (when files (mention/active input))]
    (mention/options query (files))
    (when (and (str/starts-with? input "/") (not (str/includes? input "\n")))
      (let [[command arg] (str/split input #"\s+" 2)]
        (if (nil? arg)
          (for [{:keys [name help required? args]} (menu registry pending) :when (str/starts-with? name command)]
            (cond-> [name help]
              required? (conj {:required? true :label (str name " " args)})))
          (when-let [suggest (:suggest (registry command))]
            (suggest (assoc options :registry registry) arg)))))))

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
