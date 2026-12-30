(ns parensail.workspace.failure
  "What tells a reader why a command failed. The REPL process uses this too."
  (:require [clojure.string :as str]))

(def ^:private limit "The lines that a reader sees." 4)

(def ^:private naming
  "A line that programs write to name an error, such as `error: …` or `ValueError: …`.
  A count such as `failed: 0` is none."
  #"(?i)(?:^|[\s:\[(])(?:\w*error|\w*exception|fatal|panic|failed|failure)(?:\[\w+\])?[:!\]](?!\s*0\b)|^\w+(?:Error|Exception)$")

(defn- lines [text]
  (when (string? text) (remove str/blank? (str/split-lines text))))

(defn cause
  "The first errors that a command names, in either stream: one line can hold several
  programs, and what follows the first error is often only its result. Without a
  named error, the end of what it wrote as errors, or else of its output."
  [{:keys [out err]}]
  (let [[out err] (map lines [out err])
        named #(seq (filter (partial re-find naming) %))]
    (str/join "\n" (or (some->> (or (named err) (named out)) (take limit))
                       (take-last limit (or (seq err) out))))))

(def ^:private asking
  "Programs whose exit code 1 is the answer no, such as a search without a match."
  #{"grep" "egrep" "fgrep" "rg" "diff" "cmp" "test" "[" "which" "pgrep"})

(defn answers-no?
  "Whether a command ended with exit code 1 only because the last program of its line
  found nothing. After && or || it can also be the exit code of another program."
  [args {:keys [exit err]}]
  (boolean
   (when (and (= 1 exit) (str/blank? err) (every? string? args))
     (let [line (if (next args) (first args) (str/replace (str (first args)) #"(?s)'[^']*'|\"(?:\\.|[^\"\\])*\"" "_"))
           end (last (remove str/blank? (str/split line #"[;\n]")))]
       (when-not (re-find #"&&|\|\|" (str end))
         (contains? asking (last (str/split (str (re-find #"\S+" (str (last (str/split (str end) #"\|"))))) #"/"))))))))

(defn causes
  "The cause of the first of several failures, and then the last line of the last one."
  [[first & more]]
  (let [found (lines first), last-line (some-> (last more) lines last)]
    (str/join "\n" (if (and last-line (not (some #{last-line} found)))
                     (concat (take (dec limit) found) [last-line])
                     found))))
