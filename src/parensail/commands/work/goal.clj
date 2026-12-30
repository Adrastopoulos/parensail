(ns parensail.commands.work.goal
  (:require [clojure.string :as str]
            [parensail.ui.client :as client]
            [parensail.ui.terminal :as term]))

(defn- parsed
  "The goal and its options, which come first."
  [line]
  (loop [text (str/trim line), options {}]
    (if-let [[all option quoted bare] (re-find #"(?s)\A--(check|turns|hours)\s+(?:\"((?:[^\"\\]|\\.)*)\"|(\S+))\s*" text)]
      (let [value (if quoted (str/replace quoted #"\\(.)" "$1") bare)]
        (recur (subs text (count all)) (assoc options (keyword option) (if (= "check" option) value (or (parse-long value) (parse-double value))))))
      [text options])))

(def command
  {:rest 0 :args "[--check \"COMMAND\"] [--turns N] [--hours N] TEXT|pause|resume|clear" :beside? true
   :help "Work on by itself until this is reached. Esc pauses"
   :suggest (fn [_ part] (for [[word help] [["pause" "Stop after this turn"] ["resume" "Go on"] ["clear" "Forget the goal"]] :when (str/starts-with? word part)] [word help]))
   :run (fn ([_] (client/call! :goal :show))
          ([_ text] (if (#{"pause" "resume" "clear"} text)
                      (client/call! :goal (keyword text))
                      (apply client/call! :goal :start (parsed text)))))
   :show (fn [{:keys [ui]} text] (term/note! ui text))})
