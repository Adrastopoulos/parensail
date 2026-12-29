(ns parensail.setup.numbered
  "The questions of the setup as numbered lines, for a terminal that cannot do more
  and for a pipe."
  (:require [clojure.string :as str]
            [parensail.ui.picker :as picker]))

(def ^:private limit 12)

(defn- read-answer! [question secret?]
  (if-let [console (when secret? (System/console))]
    (some-> (.readPassword console "%s" (object-array [question])) String.)
    (do (print question) (flush) (read-line))))

(defn- show-items! [items]
  (doseq [[i {:keys [label detail]}] (map-indexed vector (take limit items))]
    (println (str (format "  %2d  " (inc i)) label (when (seq detail) (str "  (" detail ")")))))
  (when (> (count items) limit)
    (println (str "      and " (- (count items) limit) " more. Type a part of a name to find one."))))

(defn- choose!
  "The item that the answer names, by its number or by a part of its text."
  [{:keys [items first?] :as form}]
  (loop [shown (vec items)]
    (show-items! shown)
    (println (if first? "   0  End" "   0  Back"))
    (let [answer (some-> (read-answer! "Number, or Enter for 1: " false) str/trim)
          n (some-> answer parse-long)
          found (when answer (picker/options (assoc form :text answer)))]
      (println)
      (cond
        (nil? answer) :stop
        (= 0 n) :back
        (= "" answer) {:value (:value (first shown))}
        (and n (<= 1 n (min limit (count shown)))) {:value (:value (nth shown (dec n)))}
        (some #(= answer (:label %)) items) {:value (some #(when (= answer (:label %)) (:value %)) items)}
        (= 1 (count found)) {:value (:value (first found))}
        (seq found) (recur found)
        :else (do (println (str "Nothing in the list has " (pr-str answer) "."))
                  (recur (vec items)))))))

(defn- form! [{:keys [title notes problem items secret?] :as form}]
  (when problem (println problem))
  (println title)
  (when notes (println notes))
  (if items
    (choose! form)
    (let [answer (read-answer! (if secret? "Not shown, 0 for back: " "0 for back: ") secret?)]
      (println)
      (cond (nil? answer) :stop
            (= "0" (str/trim answer)) :back
            :else {:value (str/trim answer)}))))

(defn asker
  "The functions that `parensail.ui.glass/converse!` describes."
  []
  {:form! form!
   :during! (fn [text run!]
              (println (str text " …"))
              [(run! (fn [{:keys [notes]}] (when notes (println notes))))])})
