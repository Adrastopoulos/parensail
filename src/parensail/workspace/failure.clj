(ns parensail.workspace.failure
  "What tells a reader why a command failed. The REPL process uses this too."
  (:require [clojure.string :as str]))

(defn- lines [text]
  (when (string? text) (seq (remove str/blank? (str/split-lines text)))))

(defn cause
  "The end of what a failed command wrote as errors. Without that, the lines of its
  output that name an error, because other output can follow them, or its end."
  [{:keys [out err]}]
  (str/join "\n" (take-last 20 (or (lines err)
                                   (seq (filter #(re-find #"(?i)\b(error|fatal|failed|failure|exception|panic)\b" %) (lines out)))
                                   (lines out)))))
