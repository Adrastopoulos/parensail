(ns parensail.ui.views
  "Text of the summaries that several commands and the console show."
  (:require [clojure.string :as str]))

(defn- counted [n noun]
  (str n " " noun (when-not (= 1 n) "s")))

(defn changes-heading
  "Heading for (changes). Counts describe only retained entries."
  [items omitted]
  (let [shown (count items)
        exits (keep :exit items)]
    (str (if omitted (str "Last " shown "/" (+ shown omitted)) "Changes")
         " · " (counted (count (into #{} (keep :path) items)) "file")
         " · " (counted (count exits) "command")
         " · " (count (remove zero? exits)) " nonzero")))

(defn change-list
  "The retained rows of (changes). A file event has path, line, added, removed;
  a command event has command and exit."
  [items]
  (str/join "\n" (for [{:keys [path line added removed command exit]} items]
                   (if path
                     (str path ":" line "  +" added " −" removed)
                     (str "exit " exit "  " command)))))

(defn token-summary
  "Token usage for (context). Unreported fields are absent, not zero."
  [counts]
  (str/join " · " (for [[key label] [[:input "input"] [:output "output"]
                                     [:cache-read "cache read"] [:cache-write "cache write"]]
                        :let [n (counts key)] :when n]
                    (str n " " label))))

(defn- cause-lines [{:keys [cause exit]}]
  ;; A command prints its own cause last, after what it did before.
  ((if exit #(take-last 4 %) #(take 1 %)) (remove str/blank? (str/split-lines (str cause)))))

(defn- outcome
  "What came out of a cell, in words or a number that a person can read, or nil.
  Data, a list of lines and a bare yes or no are for the model."
  [result]
  (let [lines (remove str/blank? (str/split-lines (str result)))
        lines (if (= "nil" (last lines)) (butlast lines) lines)
        text (when (= 1 (count lines)) (str/replace (str/trim (first lines)) #"^\"(.*)\"$" "$1"))]
    (when (and text (< 0 (count text) 60) (not (re-find #"[{}\[\]\\\"]|^(?:[:#(].*|true|false)$" text)))
      (str "→ " text))))

(defn step
  "A cell as a :step block. The result is the text that the model got. :failed is
  false for a cell that ran to its end. Without it that is unknown. :running is the
  ID under which a cell goes on in the background."
  [{:keys [title code result stopped? failed running change command note]}]
  (let [lines (when (and failed (not stopped?)) (seq (cause-lines failed)))
        ;; The words of a command stand below the step, as the command wrote them.
        below? (and lines (:exit failed))
        exit (when-not stopped? (:exit failed))
        result (when-not (contains? #{"nil" "\"\""} result) (not-empty (str/trim (str result))))]
    (cond-> {:mark (cond stopped? :stopped running :running failed :bad (false? failed) :good :else :open)
             :title (or title (str "clj " code))
             :detail (cond stopped? result
                           running (str "goes on · (jobs \"" running "\")")
                           failed (when-not below? (first lines))
                           change (str (:path change) ":" (:line change))
                           command command
                           title (outcome result)
                           result (str "→ " result))
             :note (str/join "  " (remove nil? [(when change (str "+" (:added change) " −" (:removed change)))
                                                (when exit (str "exit " exit))
                                                note]))}
      below? (assoc :lines (vec lines)))))

(defn ended
  "The end of a job in the background as a :step block."
  [{:keys [label state exit cause note]}]
  (step {:title label :stopped? (= :stopped state) :note note
         :failed (if (= :failed state) (cond-> {:cause (or cause "")} exit (assoc :exit exit)) false)}))

(defn turn-summary
  "Compact completion line: elapsed time, steps, distinct files and line counts."
  [{:keys [elapsed cells files added removed]}]
  (str elapsed " · " (counted cells "step")
       (when (pos? files) (str " · " (counted files "file") " · +" added " −" removed))))
