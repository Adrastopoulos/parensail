(ns parensail.ui.pager-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.pager :as pager]))

(deftest a-page-can-be-read-to-the-end-and-resized-without-skipping-content
  (let [lines (mapv #(str "paragraph " %) (range 31))
        start (pager/layout (pager/document "Source 1" (str/join "\n" lines)) 55 17)
        next-pages (take 4 (iterate #(pager/move % :forward) start))
        end (last next-pages)]
    (is (= lines (vec (distinct (mapcat (comp :lines pager/visible) next-pages)))))
    (is (= ["paragraph 30"] (take-last 1 (:lines (pager/visible (pager/move end :forward))))))
    (is (= (first lines) (first (:lines (pager/visible (pager/layout start 120 80))))))
    (is (= "paragraph 20" (first (:lines (pager/visible (pager/move end :older))))))
    (is (= "paragraph 30" (last (:lines (pager/visible (pager/layout end 120 60))))))))

(deftest navigation-never-displays-terminal-codes-and-switching-cells-resets-the-offset
  (let [cells [{:code "(inc 41)" :result "42"}
               {:code "(slurp file)" :result (str "\033[2J\u202e" (.repeat "detail\n" 50))}]
        open (pager/layout (pager/open-cells cells) 45 14)
        previous (-> open (pager/move :forward) (pager/move :older) (pager/layout 45 14))]
    (is (not (re-find #"[\u001b\u202e]" (str (:lines (pager/visible open))))))
    (is (str/includes? (str (pager/visible previous)) "42"))
    (is (= previous (pager/layout (pager/move previous :older) 45 14)))))
