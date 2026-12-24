(ns parensail.commands.models.models
  (:require [clojure.string :as str]
            [parensail.ribbon :as ribbon]))

(def command
  {:args "[FILTER]" :help "List available models and known context windows" :lane :inspect
   :run (fn [{:keys [session bench say]} arg]
          (let [filter-text (str/lower-case (or arg ""))
                current (:model @(:state session))
                items (for [id ((:list! bench)) :when (str/includes? (str/lower-case id) filter-text)]
                        (str (if (= id current) "› " "  ") id
                             (when-let [n ((:window bench) id)] (str "  " (ribbon/tokens n)))))]
            (if (seq items) (say (str/join "\n" items)) (say "No matching models."))))})
