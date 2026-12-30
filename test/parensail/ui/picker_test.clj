(ns parensail.ui.picker-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.ui.glass :as glass]
            [parensail.ui.picker :as picker]
            [parensail.ui.terminal :as terminal]
            [parensail.ui.theme :as theme]
            [support.emulator :refer [await! shown with-screen]]))

(def ^:private fruit
  {:title "Which one?" :items (for [i (range 30)] {:label (str "item-" i) :detail (if (even? i) "sweet" "sour") :value i})})

(defn- outcome [form & texts] (:outcome (reduce picker/type-text form texts)))
(defn- text [form size] (str/join "\n" (:rows (picker/rows form nil size))))

(deftest keys-choose-from-the-list
  (is (= {:value 0} (outcome fruit "\r")))
  (is (= {:value 2} (outcome fruit "\033[B\033[B" "\r")))
  (is (= {:value 29} (outcome fruit "\033OA\r")))
  (is (= {:value 13} (outcome fruit "13 SOUR\r")))
  (is (= {:value 1} (outcome fruit "1x" "\177" "\r")))
  (is (nil? (outcome fruit "nothing\r")))
  (is (= [:back :stop :stop] [(outcome fruit "a\033") (outcome fruit "a\003") (outcome fruit "\004")]))
  (is (nil? (outcome fruit "\033[C\033[1;5D\033x\t"))))

(deftest a-pasted-key-is-one-line-and-never-shown
  (let [form (picker/type-text {:title "Key" :secret? true} "\033[200~sk-1\r\n\033[201~2")]
    (is (= {:value "sk-12"} (outcome form "\r")))
    (is (not (str/includes? (text form {:cols 60 :height 10}) "sk")))))

(deftest rows-fit-and-keep-the-marked-item-and-the-place-to-type
  (doseq [cols [12 40 100] height [3 5 16] index [0 15 29] typed ["" "sweet"]]
    (let [form (assoc fruit :index index :text typed :notes (.repeat "word " 30) :problem "It failed.")
          {:keys [rows cursor]} (picker/rows (cond-> form (seq typed) (assoc :index 3)) nil {:cols cols :height height})]
      (is (<= (count rows) height))
      (is (every? #(< (theme/columns %) cols) rows))
      (is (some #(str/starts-with? (str %) "❯ item") rows))
      (is (< (second cursor) (count rows))))))

(deftest a-form-of-the-core-takes-all-keys-and-the-draft-stays
  (with-screen {}
    (fn [{:keys [ui glass send!] :as app}]
      (let [line (future (terminal/prompt! ui))
            _ (send! "dra")
            answer (future (glass/converse! glass (fn [{:keys [form! during!]}]
                                                    [(form! fruit) (form! {:title "Name?"}) (during! "Asking" (fn [_] (Thread/sleep 60000)))])))]
        (is (await! #(str/includes? (shown app) "Which one?")))
        (let [asked (future (glass/ask! glass {:outside-sandbox ["/bin/echo" "hello"]}))]
          (send! "item-7")
          ;; What live code can send.
          (terminal/input! ui "\r")
          (send! "\r")
          (is (await! #(str/includes? (shown app) "Name?")))
          (send! "typed\r")
          (is (await! #(str/includes? (shown app) "Asking")))
          (is (not (str/includes? (shown app) "Run on host")))
          (send! "\033")
          (is (= [{:value 7} {:value "typed"} :back] (deref answer 3000 :timeout)))
          (is (= "dra" (deref line 3000 :timeout)))
          (is (await! #(str/includes? (shown app) "Run on host")))
          ;; The draft was typed a moment ago, and a key still belongs to it for a second.
          (Thread/sleep 1100)
          (send! "n")
          (is (false? (deref asked 3000 :timeout))))))))
