(ns parensail.commands.context.recall
  (:require [parensail.commands :as commands]
            [parensail.recall :as recall]
            [parensail.terminal :as term]))

(defn- show! [ui messages arg]
  (let [[_ number query] (re-matches #"(?s)#([0-9]+)(?:\s+(.+))?" arg)]
    (if (and number (not query))
      (let [{:keys [index role content]} (recall/read-message messages (parse-long number))]
        (term/note! ui (str "#" index "  " role))
        (if (= role "assistant") (term/answer! ui content) (term/message! ui content)))
      (let [opts (if number {:before (parse-long number)} {})
            hits (recall/search messages (or query arg) opts)]
        (if (seq hits)
          (doseq [{:keys [index role excerpt]} hits]
            (term/prose! ui (str "#" index "  " role "  " excerpt)))
          (term/note! ui "No matches in this conversation."))
        (when (= 10 (count hits))
          (term/note! ui (str "  Search earlier  /recall #" (:index (peek hits)) " TEXT")))))))

(def command
  {:args "[#N] [TEXT]" :help "Search this conversation, read #N, or search before #N" :lane :inspect
   :run (fn [{:keys [ui session registry say]} arg]
          (if arg (show! ui (:messages @(:state session)) arg) (say (commands/help registry "recall"))))})
