(ns parensail.commands.web.open
  (:require [clojure.string :as str]
            [parensail.commands :as commands]
            [parensail.terminal :as term]))

(defn- show! [ui {:keys [url title status text next location]} id]
  (term/trace! ui (str "  " status "  ") (or title url) "1;36")
  (when location (term/message! ui (str "Redirect not followed: " location)))
  (when text
    (let [more (when next (str " · more: /open " id " " next))]
      (term/browse! ui (str "Source " id more) (str url "\n" text)))))

(def command
  {:args "N [OFFSET]" :required? true :help "Read a numbered result after URL approval or continue at an offset"
   :suggest (fn [{:keys [sources]} arg]
              (for [[i {:keys [title]}] (map-indexed vector sources)
                    :let [id (str (inc i))] :when (str/starts-with? id arg)] [id title]))
   :run (fn [{:keys [ui start! registry] {:keys [web-results open-page!]} :session} arg]
          (let [[id offset & extra] (when arg (str/split arg #"\s+"))
                n (some-> id parse-long)
                pos (some-> offset parse-long)
                sources @web-results
                url (when (and n (<= 1 n (count sources))) (:url (nth sources (dec n))))]
            (if (and url open-page! (not extra) (or (nil? offset) (nat-int? pos)))
              (start! #(do (term/status! ui "Reading source")
                           (show! ui (if offset (open-page! url pos) (open-page! url)) id)))
              (term/note! ui (commands/help registry "open")))))})
