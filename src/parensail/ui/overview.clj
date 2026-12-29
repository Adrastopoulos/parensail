(ns parensail.ui.overview
  "One screen with every open chat of this computer. Those that need the person come
  first. It only shows them: an answer to a question needs a key in that chat."
  (:require [clojure.string :as str]
            [parensail.ui.glass :as glass]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.theme :as theme]))

(defn- place
  "What a chat is for the person. A chat that rests while its jobs run goes on by itself."
  [{:keys [state jobs]}]
  (case state
    "asks" :asks
    "idle" (if (pos? (or jobs 0)) :goes-on :rests)
    "works" :works
    "silent" :silent
    :unknown))

(def ^:private order [:asks :rests :silent :unknown :goes-on :works])

(defn ordered
  "The chats that need the person first. A question that waits longest comes before the
  others, and of the chats that rest, the one that ended last."
  [chats]
  (sort-by (fn [{:keys [quietSeconds id] :as chat}]
             (let [place (place chat), quiet (or quietSeconds 0)]
               [(.indexOf ^java.util.List order place) (if (= :rests place) quiet (- quiet)) id]))
           chats))

(defn- age [seconds]
  (when seconds
    (cond (< seconds 60) (str seconds "s")
          (< seconds 3600) (str (quot seconds 60) "m")
          (< seconds 86400) (str (quot seconds 3600) "h")
          :else (str (quot seconds 86400) "d"))))

(defn- label [{:keys [step jobs] :as chat}]
  (case (place chat)
    :asks ["asks you" :accent]
    :rests ["done" :good]
    :silent ["does not answer" :bad]
    :unknown ["older version" :dim]
    :goes-on [(str "waits for " jobs (if (= 1 jobs) " job" " jobs")) :muted]
    :works [(if (= "cell" step) "runs a step" "thinks") :muted]))

(defn- one-line [text]
  (str/trim (str/replace (str text) #"[\s\p{Cc}\p{Cf}]+" " ")))

(defn rows
  "The screen as attributed rows of at most width columns."
  [chats theme width]
  (let [asking (count (filter #(= :asks (place %)) chats))
        head (str (count chats) (if (= 1 (count chats)) " open chat" " open chats")
                  (when (pos? asking) (str " · " asking (if (= 1 asking) " asks you" " ask you"))))
        clip #(theme/clip-row % width)]
    (into [(clip (theme/line theme ["  "] [head :strong])) (theme/line theme [""])]
          (mapcat (fn [{:keys [title workspace quietSeconds question said] :as chat}]
                    (let [[text key] (label chat)
                          more (one-line (or question said))]
                      (cond-> [(clip (theme/line theme ["  "] [(format "%-16s" text) key] [(format "%4s  " (or (age quietSeconds) "")) :dim]
                                                 [(or (not-empty (one-line title)) "New chat") :strong]
                                                 [(str " · " (ribbon/path workspace)) :muted]))]
                        (seq more) (conj (clip (theme/line theme [(.repeat " " 24)] [more (if question :text :muted)])))
                        true (conj (theme/line theme [""])))))
                  (ordered chats)))))

(defn text
  "The same without colors, for a program."
  [chats]
  (str/join "\n" (map #(str/trimr (str %)) (rows chats nil 200))))

(def ^:private pause-ms 2000)

(defn show!
  "Shows what (conditions) returns until the person leaves with q, Esc or Ctrl+C."
  [conditions]
  (let [left (promise)
        chats (atom [])
        offset (atom 0)
        screen (promise)
        draw! (fn []
                (let [glass @screen
                      {:keys [cols] height :rows} (glass/region glass)
                      colors (glass/colors glass)
                      theme (when-not (false? colors) (theme/theme colors))
                      all (rows @chats theme (- cols 2))
                      room (dec height)
                      from (swap! offset #(max 0 (min % (- (count all) room))))
                      shown (mapv theme/ansi (take room (drop from all)))
                      hint (theme/ansi (theme/line theme ["  q leaves" :dim] [(when (< (+ from room) (count all)) " · ↓ more") :dim]))]
                  (glass/frame! glass {:rows (-> shown (into (repeat (- room (count shown)) "")) (conj hint)) :cursor [0 0] :dock 0})))
        key! (fn [text]
               (cond (re-find #"\A(?:q|\u001b|\u0003|\u0004)\z" text) (deliver left true)
                     (re-find #"\u001b[\[O]B|\A[j ]\z" text) (do (swap! offset inc) (draw!))
                     (re-find #"\u001b[\[O]A|\Ak\z" text) (do (swap! offset dec) (draw!))))
        glass (glass/connect {:on-input key! :on-size (fn [_] (draw!)) :on-pause (fn [_]) :on-reset #(deliver left true)
                              :on-colors (fn [_] (draw!)) :on-recover (fn [_])})]
    (deliver screen glass)
    (try
      (glass/start! glass #(deliver left true))
      (loop []
        (reset! chats (vec (conditions)))
        (draw!)
        (when-not (deref left pause-ms nil) (recur)))
      (finally ((:close! glass))))))
