(ns parensail.views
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

(defn failure
  "Why a cell failed, from its result: :detail, and :exit if a command ended it.
  Nil if the result is not an error."
  [result]
  (when-let [[_ cause] (re-find #"(?m)^Error: ((?s:.*))" (str result))]
    (let [[_ exit output] (re-find #"(?s)\ACommand exited (\d+): (.*)" cause)]
      ;; A command prints its own cause last, after what it did before.
      (if exit
        {:exit (parse-long exit) :detail (last (remove str/blank? (str/split-lines output)))}
        {:detail (first (remove str/blank? (str/split-lines cause)))}))))

(defn step
  "A finished cell as a :step block. The result is the text that the model got."
  [{:keys [title code result stopped? change command note]}]
  (let [{:keys [exit detail] :as failed} (when-not stopped? (failure result))
        result (when-not (contains? #{"nil" "\"\""} result) (not-empty (str/trim (str result))))]
    {:mark (cond stopped? :stopped failed :bad :else :good)
     :title (or title (str "clj " code))
     :detail (cond stopped? result
                   failed detail
                   change (str (:path change) ":" (:line change))
                   command command
                   (and result (or (not title) (< (count result) 60))) (str "→ " result))
     :note (str/join "  " (remove nil? [(when change (str "+" (:added change) " −" (:removed change)))
                                        (when exit (str "exit " exit))
                                        note]))}))

(defn turn-summary
  "Compact completion line: elapsed time, steps, distinct files and line counts."
  [{:keys [elapsed cells files added removed]}]
  (str elapsed " · " (counted cells "step")
       (when (pos? files) (str " · " (counted files "file") " · +" added " −" removed))))
