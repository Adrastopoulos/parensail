(ns parensail.commands.web.search
  (:require [parensail.terminal :as term]))

(def command
  {:args "QUERY" :required? true :help "Send this query to your search provider, without a model call" :lane :serial
   :run (fn [{:keys [ui session]} query]
          (cond
            (not (:search! session)) (term/note! ui "Search is unavailable. Enable :web in trusted settings outside read-only mode.")
            (= :off (:search @(:policy session))) (term/note! ui "Web search is off. Use /web ask to enable it.")
            :else (do (term/status! ui "Searching the web") ((:search! session) query))))})
