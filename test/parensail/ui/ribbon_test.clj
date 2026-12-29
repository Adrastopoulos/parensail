(ns parensail.ui.ribbon-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.theme :as theme])
  (:import [org.jline.utils AttributedString]))

(def ^:private view {:dir (ribbon/path "/projects/another project/売上/cart")
                     :branch "feature/metrics" :changed 3 :model "lab/model-id" :effort "medium"
                     :mode :full :input 32000 :window 128000 :theme (theme/theme nil)})

(deftest long-remote-names-never-wrap-or-control-the-composer
  (doseq [width [20 23 32 42 48 64 79 82 120 220]
          extra [{:model "\033[2J\n100%\r\u202e" :branch "bad\rbranch"}
                 {:model (.repeat "界" 150) :activity "Thinking · 42 steps · 3m 02s"}
                 {:model "example" :input nil :window nil :changed 0 :unsaved? true}]]
    (let [{:keys [^AttributedString footer rule working]} (ribbon/render (merge view extra) width 23)]
      (doseq [^AttributedString row (remove nil? [footer rule working])]
        (is (<= (.columnLength row) width))
        (is (not (re-find #"[\n\r\u001b\u202e]" (str row)))))
      (is (str/includes? (str footer) "full access") (str "access stays visible at " width)))))

(deftest known-and-unknown-windows-use-only-reported-input
  (let [plain #(str (:footer (ribbon/render % 110 25)))]
    (doseq [label ["cart" "feature/metrics ±3" "full access" "lab/model-id medium" "32k · 25%"]]
      (is (str/includes? (plain view) label)))
    (is (not (str/includes? (plain (dissoc view :input)) "%")))
    (is (not (str/includes? (plain (dissoc view :window)) "%")))
    (is (str/includes? (plain (dissoc view :window)) "32k"))
    (is (str/includes? (plain (assoc view :input 0)) "0%"))
    (is (str/includes? (plain (assoc view :input 129000)) "100%"))
    (is (nil? (ribbon/render view 10 2)))))
