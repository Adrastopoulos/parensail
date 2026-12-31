(ns parensail.ui.overview-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.overview :as overview]))

(deftest chats-that-need-the-person-come-first
  (let [chats [{:id "a" :state "works" :step "model" :title "Works" :workspace "/w" :quietSeconds 3 :jobs 0}
               {:id "b" :state "idle" :title "Builds" :workspace "/w" :quietSeconds 90 :jobs 2}
               {:id "c" :state "idle" :title "Old answer" :workspace "/w" :quietSeconds 7200 :jobs 0 :said "All\u001b[2J tests\nare green."}
               {:id "d" :state "idle" :title "New answer" :workspace "/w" :quietSeconds 60 :jobs 0}
               {:id "e" :state "asks" :title "Short wait" :workspace "/w" :quietSeconds 5 :jobs 0 :question "Run on host: make"}
               {:id "f" :state "asks" :title "Long wait" :workspace "/w" :quietSeconds 600 :jobs 0 :question "Push?"}
               {:id "g" :state "silent" :workspace "/w"}
               {:id "h" :state "unknown" :workspace "/w"}]
        text (overview/text {:chats chats})]
    (is (= ["f" "e" "d" "c" "g" "h" "b" "a"] (map :id (overview/ordered chats))))
    (is (str/includes? text "8 open chats · 2 ask you"))
    (is (re-find #"asks you +10m  Long wait · /w\n +Push\?" text))
    (is (not (str/includes? text "\u001b")) "What a chat says cannot control the terminal.")
    (doseq [width [20 60 200] row (overview/rows {:chats chats :marked "f" :folder "/w"} nil width)]
      (is (<= (.columnLength ^org.jline.utils.AttributedString row) width)))))

(deftest a-question-is-whole-only-when-its-last-line-was-on-the-screen
  (let [asked {:title "Deploy" :folder "/work/site" :text (str "Run on host: " (str/join " " (repeat 60 "echo safe;")) " rm\u001b[2K -rf /work\u202e")}
        show #(overview/question-rows asked nil {:width 40 :height 12 :offset %})
        text (fn [shown] (str/join "\n" (map str (:rows shown))))]
    (is (str/includes? (text (show 0)) "in /work/site"))
    (is (not (:whole? (show 0))))
    (is (str/includes? (text (show 0)) "Read to the end"))
    (is (not (str/includes? (text (show 0)) "y allows")))
    (let [end (show 1000)]
      (is (:whole? end))
      (is (str/includes? (text end) "y allows it once"))
      (is (re-find #"rm�\[2K -rf" (str/replace (text end) #"\n  ┃ " "")) "What could hide a part of the command is visible."))
    (doseq [height [4 12 60]] (is (>= height (count (:rows (overview/question-rows asked nil {:width 40 :height height :offset 0})))) height))))
