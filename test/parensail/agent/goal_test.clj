(ns parensail.agent.goal-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.agent.goal :as goal]
            [parensail.session.ledger :as ledger])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- drive!
  "Runs turns as the chat does, each for an event, until none is due. turn! plays the agent
  and returns whether it did anything. Returns the notices."
  [goals events turn! & [evaluate!]]
  (loop [n 0]
    (let [[sent] (reset-vals! events [])]
      (is (<= (count (filter #(= :goal (:type %)) sent)) 1) "One turn is due at a time.")
      (when (and (some #(= :goal (:type %)) sent) (< n 100))
        (when (goal/pursue! goals {:evaluate! (or evaluate! (constantly "nil")) :running (constantly 0) :event! identity :prompt! turn!})
          (goal/turn-ended! goals nil))
        (recur (inc n))))))

(defn- opened [ledger]
  (let [events (atom []), said (atom [])]
    {:events events :said said
     :goals (goal/open ledger (fn [event] (swap! events conj event) (when (:text event) (swap! said conj (:text event)))))}))

(defn- start! [{:keys [goals]} text options] (goal/start! goals text options) (goal/announce! goals))

(deftest the-check-decides-that-a-goal-is-reached
  (let [{:keys [goals events said] :as chat} (opened nil)
        prompts (atom []), passes (atom ["{:pass false :out \"2 failures\"}" "{:pass true}"]), checks (atom [])]
    (start! chat "All tests pass" {:check "bin/test"})
    (drive! goals events
            (fn [text] (when (< 1 (count (swap! prompts conj text))) (goal/end! goals :reached "I ran them.")) true)
            (fn [code] (swap! checks conj code) (ffirst (swap-vals! passes rest))))
    (is (= 3 (count @prompts)) "work, a wrong claim, a right one")
    (is (= 2 (count @checks)) "The check runs only after a claim.")
    (is (str/includes? (peek @prompts) "2 failures"))
    (is (every? #(str/includes? % "All tests pass") @prompts))
    (is (str/starts-with? (peek @said) "Goal reached after turn 3 of 50"))
    (is (not (goal/active? goals)))))

(deftest a-goal-ends-at-its-limit-without-work-and-when-the-agent-is-stuck
  (doseq [[options turn! turns said-last]
          [[{:turns 4} (constantly true) 4 "Goal stopped at its limit"]
           [{} (constantly false) 3 "Goal paused. The agent did nothing"]
           [{:hours 0.0000001} (fn [] (Thread/sleep 5) true) 0 "Goal stopped at its limit"]]]
    (let [{:keys [goals events said] :as chat} (opened nil) n (atom 0)]
      (start! chat "More" options)
      (Thread/sleep 5)
      (drive! goals events (fn [_] (swap! n inc) (turn!)))
      (is (= turns @n))
      (is (str/starts-with? (peek @said) said-last))
      (testing "and goes on when the person says so"
        (goal/resume! goals)
        (is (goal/active? goals)))))
  (let [{:keys [goals events said] :as chat} (opened nil)]
    (start! chat "More" {})
    (drive! goals events (fn [_] (goal/end! goals :blocked "I need a password.") true))
    (is (str/includes? (peek @said) "I need a password. (goal :resume)"))))

(deftest a-stop-pauses-a-failure-waits-and-a-restart-keeps-the-goal
  (let [dir (.toFile (Files/createTempDirectory "goal" (make-array FileAttribute 0)))
        ledger (assoc (ledger/open nil) :dir dir)
        {:keys [goals said] :as chat} (opened ledger)]
    (start! chat "Keep this" {:turns 9})
    (goal/turn-ended! goals (ex-info "No network" {}))
    (is (goal/active? goals))
    (is (= "The goal goes on in 1 min." (peek @said)))
    (let [{:keys [goals events said]} (opened ledger)]
      (is (str/includes? (goal/describe goals) "Keep this"))
      (goal/announce-again! goals)
      (is (= [{:type :goal}] @events))
      (goal/turn-ended! goals (InterruptedException.))
      (is (str/starts-with? (peek @said) "Goal paused."))
      (is (= "goal paused" (goal/label goals))))
    (run! #(.delete ^java.io.File %) (reverse (file-seq dir)))))
