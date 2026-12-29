(ns parensail.agent.guidance.rules
  "Rules are Markdown files that a person or a project keeps in .agents/rules. The
  front matter tells when one applies: always, when the code of a cell meets a
  condition, or when the model finds that the description matches its task."
  (:require [clojure.string :as str]
            [parensail.agent.guidance.files :as files])
  (:import [java.util.regex PatternSyntaxException]))

(def filename #"([a-z0-9]+(?:-[a-z0-9]+)*)\.md")

(def ^:private rule-limit 64)
(def ^:private always-limit 65536)
(def ^:private catalog-limit 16384)

(defn- patterns [conditions]
  (keep #(try (re-pattern %) (catch PatternSyntaxException _ nil))
        (filter string? (if (string? conditions) [conditions] (when (instance? java.util.List conditions) conditions)))))

(defn- rule [trusted? id text]
  (let [[{:strs [alwaysApply description condition]} body] (files/front-matter text)
        ;; A condition of a cloned project could take forever to match.
        patterns (when trusted? (seq (patterns condition)))
        always? (and (= "true" alwaysApply) (not patterns))]
    (cond-> {:body (str/trim body) :always? always?
             :description (or (files/one-line description)
                              (files/one-line (second (re-find #"(?m)^#+ +(.+)$" body)))
                              id)}
      patterns (assoc :patterns patterns))))

(defn scan
  "The rules in one directory by ID. Only trusted rules can hold a cell. Only the
  rules of a project can be links, to files of that project."
  [trusted? root dirs names]
  (let [read! (if trusted? files/read-file files/read-linked)
        [names more] (split-at rule-limit (sort names))
        found (for [file names
                    :let [id (second (re-matches filename file))
                          {:keys [text skipped]} (read! root dirs file)]
                    :when (or text skipped)]
                [id (if skipped
                      {:skipped skipped}
                      (update (rule trusted? id text) :description #(subs % 0 (min 1024 (count %)))))])]
    {:rules (into {} (remove (comp :skipped second)) found)
     :skipped (into (into {} (for [[id {:keys [skipped]}] found :when skipped] [id skipped]))
                    (map (fn [file] [file (str "only " rule-limit " rules are read")])) more)}))

(defn instructions
  "The text of the rules that always apply."
  [rules]
  (first
   (reduce (fn [[parts size] [id {:keys [body]}]]
             (let [size (+ size (count body))]
               (if (> size always-limit)
                 [(conj parts (str "Rule " id " always applies, but is too long to show here. Read it first: (rule/load " (pr-str id) ")")) always-limit]
                 [(conj parts (str "Rule " id ":\n" body)) size])))
           [[] 0]
           (filter (comp :always? val) rules))))

(defn operations [rules]
  (when (seq rules)
    (let [listed (remove (comp :always? val) rules)
          rows (map (fn [[id {:keys [description patterns]}]]
                      (str (pr-str id) " — " description (when patterns " You also get it before the first cell that it applies to.")))
                    listed)
          shown (count (take-while #(<= % catalog-limit) (reductions + (map count rows))))]
      {"rule/load"
       {:usage (str "(rule/load name) read a rule when its description matches the task. rule://name in a text means this.\n"
                    (str/join "\n" (take shown rows))
                    (when (< shown (count rows)) (str "\n(" (- (count rows) shown) " more rules exceed the limit of this list.)")))
        :invoke (fn [id]
                  (or (:body (get rules id))
                      (throw (ex-info (str "Unknown rule. Names: " (str/join ", " (keys rules))) {}))))}})))

(defn watcher
  "Returns a function of the code of a cell. It gives the :names and :text of the
  rules whose condition the code meets, each rule once."
  [rules]
  (let [conditional (filterv (comp :patterns val) rules)
        shown (atom #{})]
    (fn [code]
      (when-let [due (seq (for [[id {:keys [patterns body]}] conditional
                                :when (and (not (@shown id)) (some #(re-find % code) patterns))]
                            [id body]))]
        (swap! shown into (map first) due)
        {:names (mapv first due)
         :text (str "Not run yet. " (if (next due) "These rules apply" "This rule applies") " to the code of this cell."
                    " Follow it, then send the cell again, with changes where it asks for them.\n\n"
                    (str/join "\n\n" (for [[id body] due] (str "Rule " id ":\n" body))))}))))
