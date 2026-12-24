(ns parensail.commands.web.sources
  (:require [parensail.terminal :as term]))

(def command
  {:help "Show the latest search results with URLs and excerpts"
   :run (fn [{:keys [ui session]} _] (term/sources! ui @(:web-results session) true))})
