(ns parensail.commands.web.open
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(defn- show! [ui {:keys [url title status text next location]} id]
  (term/trace! ui (str "  " status "  ") (or title url) :accent)
  (when location (term/message! ui (str "Redirect not followed: " location)))
  (when text
    (let [more (when next (if id (str " · more: /open " id " " next) (str " · next offset " next)))]
      (term/browse! ui (str (if id (str "Source " id) "Page") more) (str url "\n" text)))))

(def command
  {:args "N|URL [OFFSET]" :required? true :help "Read a URL or search result with approval, or continue a saved page"
   :suggest (fn [{:keys [sources]} arg]
              (for [[i {:keys [title]}] (map-indexed vector sources)
                    :let [id (str (inc i))] :when (str/starts-with? id arg)] [id title]))
   :run (fn [{:keys [ui start! registry] {:keys [web-results open-page!]} :session} arg]
          (let [[id offset & extra] (when arg (str/split arg #"\s+"))
                n (some-> id parse-long)
                pos (some-> offset parse-long)
                sources @web-results
                url (cond (and n (<= 1 n (count sources))) (:url (nth sources (dec n)))
                          (re-find #"^https?://" id) id)]
            (cond
              (nil? open-page!) (term/note! ui "Page reads require :web in trusted settings and a writable session.")
              (or (not url) extra (and offset (not (nat-int? pos)))) (term/note! ui (commands/help registry "open"))
              :else (start! #(do (term/status! ui "Reading source")
                                 (show! ui (if offset (open-page! url pos) (open-page! url)) n))))))})
