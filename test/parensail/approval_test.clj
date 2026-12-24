(ns parensail.approval-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.approval :as approval]
            [parensail.pager :as pager]))

(deftest a-long-cell-is-readable-in-full-without-offering-a-reusable-grant
  (let [code (mapv #(str "(print " % ")") (range 21))
        panel (approval/panel {:token "ea45" :action {:cell (str/join "\n" code)}})
        pages (iterate #(pager/move % :forward) (approval/layout panel 64 18))
        displayed (map #(approval/visible % 62) (take (count code) pages))]
    (is (= code (vec (distinct (rest (mapcat :lines displayed))))))
    (doseq [{:keys [controls]} displayed]
      (is (str/includes? controls "ea45"))
      (is (not (str/includes? controls "Alt+A"))))))

(deftest wrapped-command-arguments-preserve-spaces-and-punctuation
  (let [args ["/bin/echo" "  x  50%  --   a b  "]
        view (-> (approval/panel {:token "b1ed" :action {:outside-sandbox args}})
                 (approval/layout 29 18)
                 (approval/visible 27))]
    (is (str/includes? (apply str (:lines view)) (str/join " " (map pr-str args))))))

(deftest a-manual-page-and-a-model-request-for-the-same-url-have-different-scope
  (let [url "https://example.org/offer?q=50%25"
        preview (fn [action]
                  (-> (approval/panel {:token "74b1" :action action})
                      (approval/layout 95 20)
                      (approval/visible 93)))
        manual (preview {:GET url :operator? true})
        model (preview {:GET url})]
    (is (str/includes? (first (:lines manual)) url))
    (is (not (str/includes? (:controls manual) "Alt+A")))
    (is (str/includes? (:controls model) "Alt+A"))))
