(ns parensail.repl.edit-preview-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.repl.files :as files]))

(defn- preview [original expected & args]
  (let [path (str "preview-" (random-uuid))
        events (atom [])]
    (try
      (spit path original)
      (binding [files/*changed!* #(swap! events conj %)]
        (is (= {:path path :changed (not= original expected)} (apply files/edit path args))))
      (is (= expected (slurp path)))
      (is (= (if (= original expected) [] [path]) (mapv :path @events)))
      (dissoc (first @events) :path)
      (finally (.delete (java.io.File. path))))))

(deftest shifted-disjoint-edits
  (let [event (preview "a\r\nb\r\nc\r\nd\r\ne\r\nf" "a\r\nx\r\ny\r\nb\r\nd\r\ne\r\nF"
                       [["f" "F"] ["a\r\n" "a\r\nx\r\ny\r\n"] ["c\r\n" ""]])]
    (is (= [2 2 3] ((juxt :line :removed :added) event)))
    (is (= [{:old-line 2 :line 2 :before [] :after ["x" "y"] :removed 0 :added 2}
            {:old-line 3 :line 5 :before ["c"] :after [] :removed 1 :added 0}
            {:old-line 6 :line 7 :before ["f"] :after ["F"] :removed 1 :added 1}]
           (:hunks event)))))

(deftest shared-lines-and-adjacent-ranges
  (is (= {:line 1 :before ["ab" "cd" "ef"] :after ["A" "BC" "D" "EF"] :removed 3 :added 4}
         (preview "ab\ncd\nef" "A\nBC\nD\nEF"
                  [["a" "A\n"] ["b\nc" "BC\n"] ["d" "D"] ["ef" "EF"]])))
  (is (= {:line 2 :before ["old"] :after ["new"] :removed 1 :added 1}
         (preview "keep\nold" "keep\nnew" "old" "new")))
  (is (nil? (preview "same" "same" [["same" "same"]]))))

(deftest blank-lines-and-joined-lines
  (let [event (preview "ab\ncd\nkeep\nend\n" "abcd\nkeep\nend\n\n"
                       [["b\nc" "bc"] ["end\n" "end\n\n"]])]
    (is (= [[1 1 ["ab" "cd"] ["abcd"]] [5 4 [] [""]]]
           (mapv (juxt :old-line :line :before :after) (:hunks event))))))

(deftest bounded-excerpts
  (let [long-line (str (.repeat "x" 511) "🌊")
        block #(str % "\n" (str/join "\n" (repeat 12 long-line)))
        pairs (mapv #(vector (block %) (str (block (+ 4 %)) "!")) (range 4))
        join #(str/join "\nkeep\n" (map % pairs))
        event (preview (join first) (join second) pairs)]
    (doseq [side [:before :after]]
      (is (= 8 (count (mapcat side (:hunks event)))))
      (is (= (.repeat "x" 511) (second (side (first (:hunks event)))))))))

(deftest rejected-edits-are-atomic
  (let [path (str "preview-" (random-uuid))]
    (try
      (spit path "abc")
      (binding [files/*changed!* (fn [_] (is false "Unexpected change event"))]
        (doseq [old ["bc" "missing"]]
          (is (thrown? clojure.lang.ExceptionInfo (files/edit path [["ab" "A"] [old "B"]])))
          (is (= "abc" (slurp path)))))
      (finally (.delete (java.io.File. path))))))

(deftest clipped-but-counted
  (let [pairs (mapv #(vector (str "old" %) (str "new" %)) (range 6))
        join #(str/join "\nkeep\n" (map % pairs))
        event (preview (join first) (join second) pairs)]
    (is (= [6 6] ((juxt :added :removed) event)))
    (is (= [1 3 5 7] (mapv :line (:hunks event))))
    (is (not (str/includes? (pr-str event) "keep")))))
