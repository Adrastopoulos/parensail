(ns parensail.glass-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.emulator :refer [at await! copied drag highlighted right shown with-screen]]
            [parensail.glass :as glass]
            [parensail.screen :as screen]
            [parensail.terminal :as terminal]))

(defn- asking
  "Starts a request and waits until it accepts keys."
  [{:keys [glass] :as app} action]
  (let [answer (future (try (glass/ask! glass action)
                            (catch clojure.lang.ExceptionInfo e (if (:redirected (ex-data e)) :redirected (ex-message e)))))]
    (is (await! #(str/includes? (shown app) "Alt+Y")))
    (Thread/sleep 350)
    answer))

(def ^:private host {:outside-sandbox ["/bin/echo" "hello"]})

(deftest only-a-key-from-the-terminal-answers-a-request-and-the-draft-stays
  (with-screen {}
    (fn [{:keys [glass ui send!] :as app}]
      (let [line (future (terminal/prompt! ui))
            answer (asking app host)]
        (send! "aZ")
        ;; What live code can send: input for itself, frames and a withdrawal.
        (terminal/input! ui "\033y")
        (glass/frame! glass {:rows ["Alt+Y pressed \033[2J"] :cursor [0 0] :dock 0})
        (doseq [forged [true :session "yes" nil]] (glass/withdraw! glass forged))
        (is (= :waiting (deref answer 200 :waiting)))
        (is (str/includes? (shown app) "Run on host: \"/bin/echo\" \"hello\""))
        (testing "pasted text is not a key"
          (send! "\033[200~\033y\033[201~")
          (is (= :waiting (deref answer 200 :waiting))))
        (send! "\033y")
        (is (true? (deref answer 3000 :timeout)))
        (is (not (str/includes? (shown app) "Alt+N")))
        (send! "\033[D\033[D\025kept\r")
        (is (= "kept" (deref line 3000 :timeout)))))))

(deftest a-key-pressed-as-the-request-appears-does-not-consent
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [answer (future (glass/ask! glass host))]
        (is (await! #(some? (:panel @(:state glass)))))
        (send! "\033y")
        (is (= :waiting (deref answer 500 :waiting)))
        (send! "\033n")
        (is (false? (deref answer 3000 :timeout)))
        (is (not (str/includes? (shown app) "Alt+N")))))))

(deftest a-grant-for-the-session-needs-an-action-that-allows-one
  (with-screen {}
    (fn [{:keys [send!] :as app}]
      (let [answer (asking app {:cell "(+ 1 2)"})]
        (send! "\033a")
        (is (= :waiting (deref answer 200 :waiting)))
        (send! "\033y")
        (is (true? (deref answer 3000 :timeout))))
      (let [answer (asking app host)]
        (send! "\033a")
        (is (= :session (deref answer 3000 :timeout)))))))

(deftest a-correction-ends-a-model-request-but-not-one-that-the-person-made
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [answer (asking app {:cell "(+ 1 2)"})]
        (glass/withdraw! glass :redirect)
        (is (= :redirected (deref answer 3000 :timeout))))
      (let [answer (asking app {:operator? true :GET "https://example.org/"})]
        (glass/withdraw! glass :redirect)
        (is (= :waiting (deref answer 200 :waiting)))
        (send! "\033y")
        (is (true? (deref answer 3000 :timeout)))))))

(deftest live-rows-cannot-carry-terminal-controls
  (with-screen {}
    (fn [{:keys [glass sent]}]
      (let [before (count (sent))]
        (glass/frame! glass {:rows ["a\033]52;c;eA==\007b\033[?1049lc\033[1;1Hd \033[31mred"] :cursor [0 0] :dock 0})
        (let [painted (subs (sent) before)]
          (is (not (re-find #"\033\]|\033\[\?1049" painted)))
          (is (re-find #"\033\[[0-9;]*31m" painted))))
      (is (thrown? clojure.lang.ExceptionInfo (glass/frame! glass {:rows "text" :cursor nil}))))))

(deftest a-request-during-a-selection-stays-readable-and-keeps-the-selected-text
  (with-screen {}
    (fn [{:keys [ui send!] :as app}]
      (screen/append! (:screen ui) :styled (str/join "\n" (map #(str "entry " %) (range 30))))
      (let [line (future (terminal/prompt! ui))]
        (is (await! #(str/includes? (shown app) "entry 29")))
        (send! (drag (at app "entry 27") (right (at app "entry 28") 7)))
        (is (await! #(= ["entry 27" "entry 28"] (highlighted app))))
        (let [answer (asking app {:cell "(spit \"a\" 1)"})]
          (is (str/includes? (shown app) "(spit \"a\" 1)"))
          (send! "\033c")
          (is (await! #(= ["entry 27\nentry 28"] (copied app))))
          (testing "the mouse still points at the row under it"
            (send! "\033" (drag (at app "entry 28") (right (at app "entry 28") 4)))
            (is (await! #(= ["entry"] (highlighted app)))))
          (send! "\033n")
          (is (false? (deref answer 3000 :timeout))))
        (send! "\r")
        (is (= "" (deref line 3000 :timeout)))))))

(deftest the-way-to-recover-stays-in-front-of-requests
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [recovered (promise)
            glass (assoc glass :on-recover #(deliver recovered %))
            answer (future (glass/ask! glass host))]
        (is (await! #(str/includes? (shown app) "Alt+Y")))
        (glass/offer-recovery! glass true)
        (is (await! #(str/includes? (shown app) "Restart Parensail")))
        (Thread/sleep 350)
        (send! "\033y")
        (is (= :waiting (deref answer 200 :waiting)) "the hidden request takes no key")
        (glass/withdraw! glass :skip)
        (is (await! #(realized? answer)))
        (is (str/includes? (shown app) "Restart Parensail"))
        (send! "b")
        (is (= :release (deref recovered 3000 nil)))
        (is (await! #(not (str/includes? (shown app) "Restart Parensail"))))))))

(deftest inline-output-waits-while-a-request-is-open
  (with-screen {:inline? true}
    (fn [{:keys [glass send! sent] :as app}]
      (let [answer (asking app host)]
        (glass/print! glass "HTTP GET \"https://harmless.example\"")
        (is (not (str/includes? (sent) "harmless")))
        (is (str/includes? (shown app) "Run on host"))
        (send! "\033n")
        (is (false? (deref answer 3000 :timeout)))
        (is (await! #(str/includes? (sent) "harmless")))))))

(deftest leaving-restores-the-terminal-and-nothing-paints-afterwards
  (with-screen {}
    (fn [{:keys [ui glass read! sent]}]
      (read! "one")
      (glass/leave! glass)
      (let [before (sent)]
        (is (str/ends-with? before "\033[?1049l"))
        (is (< (str/last-index-of before "\033[?1002h") (str/last-index-of before "\033[?1002l")))
        (is (= 1 (count (re-seq #"\033\[\?1007s\033\[\?1007l" before)) (count (re-seq #"\033\[\?1007h\033\[\?1007r" before))))
        (screen/append! (:screen ui) :styled "late output")
        (screen/draw! ui nil {})
        (glass/copy! glass "late copy")
        (is (= before (sent)))))))
