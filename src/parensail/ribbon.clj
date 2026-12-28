(ns parensail.ribbon
  "What surrounds the draft: the current activity above it and the status below.
  Budget terminal columns, not UTF-16 positions or ANSI bytes."
  (:require [clojure.string :as str]
            [parensail.theme :as theme])
  (:import [java.util Locale]))

(defn- safe [s]
  (str/replace (str s) #"[\p{Cntrl}\u0080-\u009f\u202a-\u202e\u2066-\u2069]" "�"))

(defn- directory [path n]
  (if (<= (theme/columns path) n)
    path
    (let [pieces (str/split path #"/")
          tail (str "…/" (str/join "/" (take-last 2 pieces)))
          leaf (last pieces)]
      (cond
        (<= (theme/columns tail) n) tail
        (<= (+ 2 (theme/columns leaf)) n) (str "…/" leaf)
        :else (theme/clip leaf n)))))

(defn path [workspace]
  (let [dir (safe workspace)
        ;; The live image has no home directory of its own.
        home (or (System/getProperty "parensail.home") (System/getProperty "user.home"))]
    (cond (= dir home) "~"
          (str/starts-with? dir (str home "/")) (str "~" (subs dir (count home)))
          :else dir)))

(defn tokens [n]
  (cond
    (nil? n) "—"
    (< n 1000) (str n)
    :else (let [k (if (< n 1000000) 1000 1000000)
                value (String/format Locale/ROOT "%.1f" (object-array [(/ (double n) k)]))]
            (str (str/replace value #"\.0$" "") (if (= k 1000) "k" "M")))))

(defn percent [n limit]
  (when (and n limit) (quot (*' 100 n) limit)))

(defn- model-name [id]
  (if-let [[_ family major minor] (re-matches #"claude-([a-z]+)-(\d{1,2})(?:-(\d{1,2}))?" id)]
    (str (str/capitalize family) " " major (when minor (str "." minor)))
    id))

(defn- context-label [{:keys [input window]}]
  (let [pct (percent input window)]
    [(when input (str (tokens input) (when pct (str " · " pct "%"))))
     (cond (and pct (>= pct 95)) :bad (and pct (>= pct 80)) :warn :else :muted)]))

(defn- facts
  "What the status shows at the right, in order. The last number is how soon a
  fact gives way in a narrow terminal. The access mode never does."
  [{:keys [model effort running-effort activity direct? mode omitted interrupted? unsaved?] :as view}]
  (let [next-level (not-empty (safe effort))
        level (when next-level
                (str (when (and activity running-effort (not= next-level running-effort))
                       (str (safe running-effort) " → "))
                     next-level))
        [context tone] (context-label view)]
    (remove (comp nil? first)
            [[(cond interrupted? "interrupted" unsaved? "no history") :warn 3]
             [(case mode :read-only "read-only" :full "full access" :auto "auto" :ask "ask" nil)
              (if (#{:read-only :full} mode) :warn :muted) 9]
             (if direct? ["Clojure REPL" :muted 5]
                 [(str (theme/clip (model-name (safe model)) 40) (when level (str " " level))) :muted 5])
             (when-not direct? [(when (pos? (or omitted 0)) (str omitted " omitted")) :muted 1])
             (when-not direct? [context tone 4])])))

(defn- joined [facts]
  (rest (mapcat (fn [[text tone]] [[" · " :dim] [text tone]]) facts)))

(defn- wide [spans] (reduce + (map (comp theme/columns first) spans)))

(defn- status [width {:keys [dir branch changed scratch? theme] :as view}]
  (let [right (loop [facts (facts view)]
                (let [spans (joined facts)
                      weakest (when (next facts) (apply min-key peek facts))]
                  (if (and weakest (> (+ 14 (wide spans)) width))
                    (recur (remove #{weakest} facts))
                    spans)))
        right (if (> (wide right) width) (update (vec right) 0 (fn [[text tone]] [(theme/clip text width) tone])) right)
        room (- width (wide right) 2)
        git (when (and branch (> room 24))
              (str (theme/clip (safe branch) (min 32 (quot room 2))) (when (pos? (or changed 0)) (str " ±" changed))))
        room (- room (if git (+ 3 (theme/columns git)) 0))
        here (if scratch? (if (>= room 20) "Scratch · (cd \"dir\")" "Scratch") (directory dir (max 1 room)))
        left (joined (cond-> [[(if (pos? room) (theme/clip here room) "") :muted]] git (conj [git :muted])))
        gap (max 0 (- width (wide left) (wide right)))]
    (apply theme/line theme (concat [["  "]] left [[(.repeat " " (int gap))]] right))))

(defn render
  "The rows around the draft, or nil without room for them. The terminal reserves
  the final column."
  [{:keys [theme activity paused?] :as view} width height]
  (when (and view (>= width 20) (>= height 5))
    (let [room (- width 4)]
      (cond-> {:footer (status room view)}
        activity (assoc :working (let [[mark text] (str/split (theme/clip (safe activity) room) #"(?<= )" 2)]
                                   (theme/line theme ["  "] [mark (if paused? :warn :accent)] [text (if paused? :warn :muted)])))
        (>= height 10) (assoc :rule (theme/line theme [(.repeat "─" (int width)) :dim]))))))
