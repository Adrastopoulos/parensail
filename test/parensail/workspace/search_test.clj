(ns parensail.workspace.search-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.workspace.search :as search])
  (:import [java.io ByteArrayInputStream]))

(defn- row [path line column text]
  (str path \u0000 line \u0000 column \u0000 text \newline))

(defn- decode [s q]
  (let [input (ByteArrayInputStream. (.getBytes ^String s "UTF-8"))
        result (search/read-matches input q)]
    (is (zero? (.available input)))
    result))

(deftest literal-byte-columns
  (let [path "-a \"雪\":\t\nb"
        q "-.*[x]"
        text (str "🌱雪\t" q "!")]
    (is (= {:matches [{:path path :line 4294967296 :column 9 :excerpt text}]
            :truncated? false}
           (decode (row path 4294967296 9 (str text \return)) q))))
  (is (= {:matches [] :truncated? false} (decode "" "x"))))

(deftest long-lines
  (let [q "needle"
        before (.repeat "雪🌱" 43000)
        after (.repeat "🍐" 300000)
        rows (str (row "a" 1 301001 (str before q after))
                  (row "b" 2 1 (str q after))
                  (row "c" 3 301001 (str before q))
                  (row "d" 4 1 q))
        {:keys [matches truncated?]} (decode rows q)
        [a b c d] (map :excerpt matches)]
    (is (false? truncated?))
    (is (= q d))
    (is (.startsWith a "…"))
    (is (.endsWith a "…"))
    (is (<= 96 (.indexOf a q) 98))
    (is (.startsWith b q))
    (is (.endsWith c q))
    (doseq [s [a b c]]
      (is (<= 198 (count s) 200))
      (is (= s (String. (.getBytes s "UTF-8") "UTF-8")))))
  (let [text (str (.repeat "a" 199) "x")]
    (is (= text (-> (decode (row "f" 1 200 (str text \return)) "x") :matches first :excerpt))))
  (doseq [n [199 200 201 5000]]
    (let [q (.repeat "a" n)
          s (-> (decode (row "f" 1 1 q) q) :matches first :excerpt)]
      (is (= (if (> n 200) (str (.repeat "a" 199) "…") q) s)))))

(deftest limit-and-drain
  (let [rows (apply str (for [i (range 1 33)] (row "f" i 1 "x")))
        exact (decode rows "x")]
    (is (= (range 1 33) (map :line (:matches exact))))
    (is (false? (:truncated? exact)))
    (is (= (assoc exact :truncated? true)
           (decode (str rows (row "tail" 33 1 (.repeat "x" 300000))) "x")))))

(deftest unicode-cuts
  (doseq [n [197 198 199 200 201 299 300 301]]
    (let [text (str (.repeat "🌱" n) "雪" (.repeat "🍐" n))
          s (-> (decode (row "f" 1 (inc (* 4 n)) text) "雪") :matches first :excerpt)]
      (is (.contains s "雪"))
      (is (<= (count s) 200))
      (is (= s (String. (.getBytes s "UTF-8") "UTF-8"))))))

(deftest invalid-utf8
  (let [bytes (.getBytes (row "file" 1 1 "x") "UTF-8")
        input (ByteArrayInputStream. bytes)]
    (aset-byte bytes 0 (byte -1))
    (is (= {:matches [] :truncated? true} (search/read-matches input "x")))
    (is (zero? (.available input)))))

(deftest bad-records-stop-without-guessing
  (let [ok (row "f" 1 1 "x")]
    (doseq [bad ["partial" (subs ok 0 (dec (count ok)))
                 (row "" 1 1 "x") (row "f" 0 1 "x") (row "f" 1 -1 "x")
                 (row "f" "9223372036854775808" 1 "x")
                 (row "f" 1 2 "雪x") (row "f" 1 1 "wrong")
                 (str (row "f" 1 5 "x") ok)
                 (row (.repeat "a" 300000) 1 1 "x")]]
      (is (= {:matches [{:path "f" :line 1 :column 1 :excerpt "x"}] :truncated? true}
             (decode (str ok bad) "x"))))))
