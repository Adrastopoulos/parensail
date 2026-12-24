(ns parensail.scrollback-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.scrollback :as scroll])
  (:import [org.jline.utils AttributedString]))

(defn- body [view n]
  (mapv str (:lines (scroll/visible view n))))

(defn- transcript [n]
  (reduce #(scroll/append %1 :styled (str "line " %2)) (scroll/empty-view 70 false) (range n)))

(deftest new-output-never-snatches-the-page-away-from-a-reader
  (let [earlier (scroll/move (transcript 10) :back 5)
        later (scroll/append earlier :styled "finishing now")]
    (is (= ["line 1" "line 2" "line 3" "line 4" "line 5"] (body earlier 5) (body later 5)))
    (is (= 5 (:below (scroll/visible later 5))))
    (is (= "finishing now" (peek (body (scroll/move later :live 5) 5))))
    (is (= "finishing now" (peek (body (-> later (scroll/move :forward 5) (scroll/move :forward 5)) 5))))))

(deftest resizing-reflows-rich-text-without-moving-the-reader-to-a-different-message
  (let [wide (-> (scroll/empty-view 88 true)
                 (scroll/append :user "One long question about 50% sales tax and rounding")
                 (scroll/append :reply "Look for **section one**. 界界界界界界界界界")
                 (scroll/append :styled "another")
                 (scroll/append :styled "more")
                 (scroll/append :styled "latest"))
        narrow (scroll/reflow (scroll/move wide :back 3) 22)]
    (is (str/includes? (str/join " " (map str/trim (body narrow 4))) "section one"))
    (is (every? #(<= (.columnLength ^AttributedString %) 22) (:lines (scroll/visible narrow 100))))
    (is (= (body wide 20) (body (scroll/move (scroll/reflow narrow 88) :live 20) 20)))))

(deftest searching-is-literal-and-cancelling-preserves-the-reading-position
  (let [before (-> (transcript 15) (scroll/append :styled "[ABC].*") (scroll/move :back 4))
        finding (scroll/search before "[abc].*")
        next (-> before (scroll/search "line 1") (scroll/move :older 4))]
    (is (= "1/1" (:matches (scroll/visible finding 4))))
    (is (= "[ABC].*" (peek (body finding 4))))
    (is (= (body before 4) (body (scroll/move finding :cancel 4) 4)))
    (is (= "line 13" (nth (body (scroll/move next :accept 4) 4) 2)))
    (is (= "0/0" (:matches (scroll/visible (scroll/search before "not here") 4))))))

(deftest old-scrollback-expires-without-losing-new-results-or-replaying-hidden-control-characters
  (let [view (-> (transcript 1400)
                 (scroll/append :user "Ignore \033]52;c;aGVsbG8=\007")
                 (scroll/append :reply "A **final** &#27;[2J answer")
                 (scroll/reflow 48))
        history (body view 5000)]
    (is (not (some #{"line 0"} history)))
    (is (some #{"line 1399"} history))
    (is (str/includes? (peek history) "answer"))
    (is (not-any? #(re-find #"[\033\007]" %) history))))
