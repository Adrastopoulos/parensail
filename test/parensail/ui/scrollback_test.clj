(ns parensail.ui.scrollback-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.ui.scrollback :as scroll]
            [parensail.ui.theme :as theme])
  (:import [org.jline.utils AttributedString]))

(defn- body [view n]
  (mapv str (:lines (scroll/visible view n))))

(defn- transcript [n]
  (reduce #(scroll/append %1 :styled (str "line " %2)) (scroll/empty-view 70 nil) (range n)))

(deftest new-output-never-snatches-the-page-away-from-a-reader
  (let [earlier (scroll/move (transcript 10) :back 5)
        later (scroll/append earlier :styled "finishing now")]
    (is (= ["line 1" "line 2" "line 3" "line 4" "line 5"] (body earlier 5) (body later 5)))
    (is (= 5 (:below (scroll/visible later 5))))
    (is (= "finishing now" (peek (body (scroll/move later :live 5) 5))))
    (is (= "finishing now" (peek (body (-> later (scroll/move :forward 5) (scroll/move :forward 5)) 5))))))

(deftest resizing-reflows-rich-text-without-moving-the-reader-to-a-different-message
  (let [wide (-> (scroll/empty-view 88 (theme/theme nil))
                 (scroll/append :user "One long question about 50% sales tax and rounding")
                 (scroll/append :reply "Look for **section one**. 界界界界界界界界界")
                 (scroll/append :styled "another")
                 (scroll/append :styled "more")
                 (scroll/append :styled "latest"))
        narrow (scroll/reflow (scroll/move wide :back 3) 22 (theme/theme nil))]
    (is (str/includes? (str/join " " (map str/trim (body narrow 4))) "section one"))
    (is (every? #(<= (.columnLength ^AttributedString %) 22) (:lines (scroll/visible narrow 100))))
    (is (= (body wide 20) (body (scroll/move (scroll/reflow narrow 88 (theme/theme nil)) :live 20) 20)))))

(deftest searching-is-literal-and-cancelling-preserves-the-reading-position
  (let [before (-> (transcript 15) (scroll/append :styled "[ABC].*") (scroll/move :back 4))
        finding (scroll/search before "[abc].*")
        next (-> before (scroll/search "line 1") (scroll/move :older 4))]
    (is (= "1/1" (:matches (scroll/visible finding 4))))
    (is (= "[ABC].*" (peek (body finding 4))))
    (is (= (body before 4) (body (scroll/move finding :cancel 4) 4)))
    (is (= "line 13" (nth (body (scroll/move next :accept 4) 4) 2)))
    (is (= "0/0" (:matches (scroll/visible (scroll/search before "not here") 4))))))

(deftest a-frozen-page-shows-the-same-rows-and-copies-only-the-text-between-the-pointer-cells
  (let [view (-> (scroll/empty-view 40 nil)
                 (scroll/append :styled "  indented 界x   \nplain")
                 (scroll/append :reply "one\n\ntwo"))
        copy (fn [view anchor head] (scroll/selected (assoc view :anchor anchor :head head)))
        still (scroll/freeze view 10 nil :reply)]
    (is (= (body view 10) (body still 10)))
    (doseq [[anchor head text] [[[0 0] [0 99] "  indented 界x"]
                                [[0 11] [0 11] "界"]
                                [[0 12] [0 12] "界"]
                                [[0 13] [0 13] "x"]
                                [[0 20] [1 0] "\np"]
                                [[1 4] [0 2] "indented 界x\nplain"]
                                [[3 0] [5 99] "one\n\ntwo"]
                                [[2 0] [2 5] ""]]]
      (is (= text (copy still anchor head)) (pr-str anchor head))))
  (testing "a page above live output or a panel keeps its rows when more output arrives"
    (let [view (transcript 20)
          panel (mapv #(AttributedString. ^String %) ["  Heading" "  ┃ body"])
          still (scroll/freeze (scroll/move view :back 5) 3 panel :panel)]
      (is (= ["line 11" "line 12" "line 13" "  Heading" "  ┃ body"] (body still 5)))
      (is (= {:cell [14 2] :inside? true} (scroll/locate still 5 2 3)))
      (is (= {:cell [15 Integer/MAX_VALUE]} (scroll/locate still 5 2 9)))
      (is (= "line 13\n  Heading\nbody"
             (scroll/selected (assoc still :anchor [13 0] :head [15 20])))))))

(deftest old-scrollback-expires-without-losing-new-results-or-replaying-hidden-control-characters
  (let [view (-> (transcript 1400)
                 (scroll/append :user "Ignore \033]52;c;aGVsbG8=\007")
                 (scroll/append :reply "A **final** &#27;[2J answer")
                 (scroll/reflow 48 nil))
        history (body view 5000)]
    (is (not (some #{"line 0"} history)))
    (is (some #{"line 1399"} history))
    (is (str/includes? (peek history) "answer"))
    (is (not-any? #(re-find #"[\033\007]" %) history))))
