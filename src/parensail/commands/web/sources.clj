(ns parensail.commands.web.sources
  (:require [parensail.ui.terminal :as term]))

(def command
  {:help "Show the latest search results with URLs and excerpts"
   :run (fn [{:keys [session]}] (vec @(:web-results session)))
   :show (fn [{:keys [ui]} sources] (term/sources! ui sources true))})
