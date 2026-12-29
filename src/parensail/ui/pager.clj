(ns parensail.ui.pager
  "An immutable view over one local document or a snapshot of completed cells.
  Cache only the current layout, never every resize or previous document."
  (:require [parensail.ui.markdown :as markdown]))

(defn document [heading text]
  {:heading heading :text text :offset 0})

(defn- select-cell [cells i]
  (let [{:keys [code result]} (nth cells i)]
    (assoc (document (str "Cell " (inc i) "/" (count cells)) (str "clj  " code "\n→  " result))
           :cells cells :index i)))

(defn open-cells [cells]
  (when (seq cells) (select-cell cells (dec (count cells)))))

(defn layout [{:keys [text offset] :as panel} cols height]
  (let [width (max 1 (- cols 4))
        rows (cond (= width (:width panel)) (:rows panel)
                   (:literal? panel) (markdown/literal-lines text width)
                   :else (markdown/text-lines text width))
        step (max 1 (min (if (:cells panel) 10 22) (- height 7)))
        end (max 0 (- (count rows) step))]
    (assoc panel :rows rows :width width :step step :end end :offset (min offset end))))

(defn move [{:keys [cells index step end offset] :as panel} action]
  (let [delta (case action (:older :back) -1 1)]
    (if (and cells (#{:older :newer} action))
      (select-cell cells (max 0 (min (dec (count cells)) (+ index delta))))
      (let [distance (if (#{:older :newer} action) 1 step)]
        (assoc panel :offset (max 0 (min end (+ offset (* delta distance)))))))))

(defn visible [{:keys [heading cells rows step offset]}]
  (let [to (min (count rows) (+ offset step))]
    {:heading (str heading
                   (when (> (count rows) step) (str " · " (inc offset) "–" to "/" (count rows)))
                   (when cells "   ↑↓ cells") " · PgUp/PgDn · Esc")
     :lines (subvec rows offset to)}))
