(ns parensail.commands.repl.live
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.live :as live]))

(defn- summary [{:keys [active unsaved error undo]}]
  (str "Live · " (if (seq active) (str/join ", " active) "built-ins")
       (when unsaved " · unsaved") (when undo " · undo available")
       (when error (str "\n" error))
       "\nPrivate to this folder. /live save persists for future --dev sessions."))

(defn- counted [n noun]
  (str n " " noun (when-not (= 1 n) "s")))
(def command
  ;; Changes need an idle session: a queued save could otherwise store a
  ;; definition that the agent adds after the person asked.
  {:args "[verify|save|undo|reset]" :repl? true :lane :setting-idle
   :help "Inspect, check, persist, roll back or reset this folder’s live definitions"
   :suggest (fn [_ part] (commands/matching part ["verify" "save" "undo" "reset"]))
   :run (fn [{{:keys [live]} :session :keys [say registry start!]} arg]
          (if-not live
            (say "Start with --dev for live development. Ordinary sessions always use the built-ins.")
            (case arg
              nil (say (summary (live/status live)))
              "save" (start! #(let [result (live/persist! live nil)]
                                (say (str "Saved " (counted (:definitions result) "definition") " · "
                                          (counted (:passed result) "example") " passed."))))
              "verify" (start! #(let [result (live/verify! live)]
                                  (say (str (counted (:passed result) "example") " passed in a fresh sandbox."))))
              ("undo" "reset") (start! #(say (summary (live/restore! live (= arg "reset")))))
              (say (commands/help registry "live")))))})
