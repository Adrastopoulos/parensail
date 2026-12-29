(ns parensail.commands.web.open
  (:require [parensail.ui.terminal :as term]))

(def command
  {:args "n|\"url\" [offset]" :required? true :help "Read a search result or a URL with approval, or continue a saved page"
   :suggest (fn [{:keys [sources]} part]
              (for [[i {:keys [title]}] (map-indexed vector sources)
                    :let [n (inc i)] :when (= part (subs (str n) 0 (min (count part) (count (str n)))))]
                [n title]))
   :run (fn [{:keys [session]} what & [offset]]
          (let [{:keys [web-results open-page!]} session
                url (if (integer? what) (:url (get (vec @web-results) (dec what))) what)]
            (when-not open-page! (throw (ex-info "Page reads require :web in trusted settings and a writable session." {})))
            (when-not (and (string? url) (re-find #"^https?://" url) (or (nil? offset) (nat-int? offset)))
              (throw (ex-info "Use (open n) for a result of (sources), or (open \"https://…\")." {})))
            (assoc (if offset (open-page! url offset) (open-page! url)) :source what)))
   :show (fn [{:keys [ui]} {:keys [url title status text next location source]}]
           (term/trace! ui (str "  " status "  ") (or title url) :accent)
           (when location (term/message! ui (str "Redirect not followed: " location)))
           (when text
             (term/browse! ui (str (if (integer? source) (str "Source " source) "Page")
                                   (when next (str " · more: (open " (pr-str source) " " next ")")))
                           (str url "\n" text))))})
