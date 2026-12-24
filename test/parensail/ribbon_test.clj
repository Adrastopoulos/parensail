(ns parensail.ribbon-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ribbon :as ribbon])
  (:import [org.jline.utils AttributedString]))

(def ^:private view {:dir (ribbon/path "/projects/another project/売上/cart")
                     :branch "feature/metrics" :changed 3 :model "lab/model-id" :effort "medium"
                     :mode :auto :input 32000 :window 128000 :color? true})

(deftest long-remote-names-never-wrap-or-control-the-composer
  (doseq [width [20 23 32 42 48 64 79 82 120 220]
          extra [{:model "\033[2J\n100%\r\u202e" :branch "bad\rbranch"}
                 {:model (.repeat "界" 150) :activity "Thinking · 42 cells · 3m 02s"}
                 {:model "example" :input nil :window nil :changed 0}]]
    (let [{:keys [^AttributedString header ^AttributedString footer]}
          (ribbon/render (merge view extra) width 23)]
      (is (<= (.columnLength header) width))
      (is (<= (.columnLength footer) (- width 2)))
      (is (not (re-find #"[\n\r\u001b\u202e]" (str header footer)))))))

(deftest known-and-unknown-windows-use-only-reported-input
  (let [plain #(str (:footer (ribbon/render % 95 25)))
        head (str (:header (ribbon/render view 95 25)))]
    (doseq [label ["cart" "feature/metrics" "auto"]] (is (str/includes? head label)))
    (doseq [label ["lab/model-id" "medium" "25%"]] (is (str/includes? (plain view) label)))
    (is (not (str/includes? (plain (dissoc view :input)) "%")))
    (is (not (str/includes? (plain (dissoc view :window)) "%")))
    (is (str/includes? (plain (dissoc view :window)) "32k"))
    (is (str/includes? (plain (assoc view :input 0)) "0%"))
    (is (str/includes? (plain (assoc view :input 129000)) "100%"))
    (is (nil? (ribbon/render view 10 2)))))
