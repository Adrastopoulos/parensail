(ns parensail.ui.overview
  "One screen with every open chat of this computer. Those that need the person come
  first. A question of one of them can be answered here, once or not at all."
  (:require [clojure.string :as str]
            [parensail.ui.glass :as glass]
            [parensail.ui.markdown :as markdown]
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
  "The screen as attributed rows of at most width columns. The first row of the chat with
  the ID marked has a mark. The head names the folder if only its chats are shown."
  [{:keys [chats marked folder]} theme width]
  (let [asking (count (filter #(= :asks (place %)) chats))
        head (str (count chats) (if (= 1 (count chats)) " open chat" " open chats")
                  (when (pos? asking) (str " · " asking (if (= 1 asking) " asks you" " ask you")))
                  (when folder (str " · only " (ribbon/path folder))))
        clip #(theme/clip-row % width)]
    (into [(clip (theme/line theme ["  "] [head :strong])) (theme/line theme [""])]
          (mapcat (fn [{:keys [title workspace quietSeconds question said] :as chat}]
                    (let [[text key] (label chat)
                          more (one-line (or question said))]
                      (cond-> [(clip (theme/line theme [(if (= marked (:id chat)) "❯ " "  ") :accent] [(format "%-16s" text) key] [(format "%4s  " (or (age quietSeconds) "")) :dim]
                                                 [(or (not-empty (one-line title)) "New chat") :strong]
                                                 [(str " · " (ribbon/path workspace)) :muted]))]
                        (seq more) (conj (clip (theme/line theme [(.repeat " " 24)] [more (if question :text :muted)])))
                        true (conj (theme/line theme [""])))))
                  (ordered chats)))))

(defn text
  "The same without colors, for a program."
  [overview]
  (str/join "\n" (map #(str/trimr (str %)) (rows overview nil 200))))

(defn question-rows
  "One question with the folder of its chat. :rows has height rows from offset on, and
  :whole? tells whether they reach the end of the command. Control characters are visible."
  [{:keys [title folder text problem]} theme {:keys [width height offset]}]
  (let [lines (fn [text] (markdown/literal-lines text (max 1 (- width 4))))
        above (concat [(theme/line theme ["  "] [(theme/clip (str (or (not-empty (one-line title)) "New chat") " asks") (- width 2)) :strong])]
                      (map #(theme/line theme ["  "] [% :muted]) (lines (str "in " folder)))
                      [(theme/line theme [""])])
        body (map #(theme/line theme ["  ┃ " :accent] [%]) (lines (str text)))
        all (vec (concat above body))
        room (max 1 (- height 2))
        from (max 0 (min offset (- (count all) room)))
        whole? (<= (count all) (+ from room))
        hint (cond problem (str problem " · Esc goes back")
                   whole? "y allows it once · n refuses it · Esc goes back"
                   :else "↓ Read to the end before you answer · Esc goes back")]
    {:whole? whole? :offset from
     :rows (-> (vec (take room (drop from all))) (conj (theme/line theme [""]))
               (conj (theme/line theme ["  "] [(theme/clip hint (- width 2)) (if problem :bad :dim)])))}))

(def ^:private pause-ms 2000)
(def ^:private settle-nanos "A key that was meant for something else must not answer." 700000000)

(defn- shown-question
  "The question on the screen after a look at the chat. Another question than before
  must be read first."
  [{:keys [id question-id] :as open} asked]
  (cond
    (nil? open) nil
    (and (map? asked) (:id asked) (= question-id (:id asked))) open
    (and (map? asked) (:id asked)) {:id id :title (:title open) :question-id (:id asked) :text (:text asked) :folder (:folder asked) :offset 0}
    (= :older asked) (assoc open :question-id nil :problem "This chat runs an older version. Answer there")
    (and (map? asked) (:text asked)) (assoc open :question-id nil :text (:text asked) :problem "Answer this in its own chat")
    :else (assoc open :question-id nil :problem "This question is not open any more")))

(defn show!
  "Shows the open chats until the person leaves with q or Ctrl+C. The functions are
  :conditions, (:question id) and (:answer! id question-id allow?). A :folder says that
  they are only for its chats."
  [{:keys [conditions question answer! folder]}]
  (let [left (promise)
        state (atom {:chats [] :offset 0 :folder folder})
        screen (promise)
        lock (Object.)
        size (fn [] (let [{:keys [cols rows]} (glass/region @screen)] {:width (- cols 2) :height rows :offset 0}))
        draw! (fn []
                (locking lock
                  (let [colors (glass/colors @screen)
                        theme (when-not (false? colors) (theme/theme colors))
                        {:keys [width height]} (size)
                        {:keys [offset open] :as now} @state
                        shown (if open
                                (let [{:keys [rows whole? offset]} (question-rows open theme {:width width :height height :offset (:offset open)})]
                                  (swap! state update :open #(when % (cond-> (assoc % :offset offset) (and whole? (not (:read-at %))) (assoc :read-at (System/nanoTime)))))
                                  rows)
                                (let [all (rows now theme width)
                                      room (dec height)
                                      at (or (first (keep-indexed (fn [i row] (when (str/starts-with? (str row) "❯") i)) all)) 0)
                                      from (max 0 (min (cond (< at (+ offset 2)) (- at 2) (< (+ offset room) (+ at 3)) (- (+ at 3) room) :else offset)
                                                       (- (count all) room)))]
                                  (swap! state assoc :offset from)
                                  (-> (vec (take room (drop from all)))
                                      (as-> rows (into rows (repeat (- room (count rows)) (theme/line theme [""]))))
                                      (conj (theme/line theme [(theme/clip "  ↑↓ choose · Enter shows a question · q leaves" width) :dim])))))
                        shown (into shown (repeat (- height (count shown)) (theme/line theme [""])))]
                    (glass/frame! @screen {:rows (mapv theme/ansi shown) :cursor [0 0] :dock 0}))))
        look! (fn []
                (let [chats (vec (ordered (conditions)))
                      {:keys [id]} (:open @state)
                      asked (when id (question id))]
                  (swap! state (fn [{:keys [marked moved? open] :as now}]
                                 (assoc now :chats chats
                                        ;; Until the person moves it, the mark is on the chat that needs them most.
                                        :marked (if (and moved? (some #(= marked (:id %)) chats)) marked (:id (first chats)))
                                        :open (if (= id (:id open)) (shown-question open asked) open))))
                  (draw!)))
        move! (fn [n]
                (swap! state (fn [{:keys [open chats marked] :as now}]
                               (if open
                                 (update-in now [:open :offset] + n)
                                 (let [i (.indexOf ^java.util.List (mapv :id chats) marked)]
                                   (cond-> now (seq chats) (assoc :moved? true :marked (:id (nth chats (max 0 (min (dec (count chats)) (+ i n)))))))))))
                (draw!))
        open! (fn []
                (let [{:keys [chats marked]} @state
                      {:keys [id title] :as chat} (first (filter #(= marked (:id %)) chats))]
                  (when (= :asks (some-> chat place))
                    (swap! state assoc :open (shown-question {:id id :title title :folder (:workspace chat) :offset 0} (question id)))
                    (draw!))))
        decide! (fn [allow?]
                  (let [{:keys [id question-id read-at]} (:open @state)]
                    (when (and question-id read-at (< settle-nanos (- (System/nanoTime) read-at)))
                      (if (answer! id question-id allow?)
                        (do (swap! state dissoc :open :moved?) (look!))
                        (do (swap! state update :open assoc :question-id nil :problem "This question is not open any more") (draw!))))))
        key! (fn [text]
               (let [open? (:open @state)]
                 (cond (#{"\u0003" "\u0004"} text) (deliver left true)
                       (and open? (#{"\u001b" "q"} text)) (do (swap! state dissoc :open) (draw!))
                       (#{"q" "\u001b"} text) (deliver left true)
                       (re-matches #"\u001b[\[O]B|j" text) (move! 1)
                       (re-matches #"\u001b[\[O]A|k" text) (move! -1)
                       (and open? (= "y" text)) (decide! true)
                       (and open? (= "n" text)) (decide! false)
                       (and (not open?) (#{"\r" "\n"} text)) (open!))))
        glass (glass/connect {:on-input key! :on-size (fn [_] (draw!)) :on-pause (fn [_]) :on-reset #(deliver left true)
                              :on-colors (fn [_] (draw!)) :on-recover (fn [_])})]
    (deliver screen glass)
    (try
      (glass/start! glass #(deliver left true))
      (loop [] (look!) (when-not (deref left pause-ms nil) (recur)))
      (finally ((:close! glass))))))
