(ns parensail.commands.work.find
  (:require [clojure.string :as str]
            [parensail.project :as project]
            [parensail.terminal :as term]))

(defn- one-line [s]
  (str/replace s #"[\\\p{Cc}\p{Cf}\p{Zl}\p{Zp}]"
               (fn [c] (if (= c "\\") "\\\\" (format "\\u%04x" (.codePointAt ^String c 0))))))

(defn- hit [{:keys [path line column excerpt]}]
  (str (one-line path) ":" line ":" column "  " (one-line excerpt)))

(def command
  {:args "TEXT" :required? true :lane :inspect
   :help "Find literal project text (path:line:byte-column, up to 32 hits)"
   :run (fn [{:keys [ui settings]} text]
          (let [{:keys [matches truncated?]} (project/search (:workspace settings) text)
                heading (str "Matches: " (count matches) (when truncated? " (results incomplete)"))]
            (if (seq matches)
              (term/browse! ui heading (str/join "\n" (map hit matches)))
              (term/note! ui heading))))})
