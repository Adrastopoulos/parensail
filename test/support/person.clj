(ns support.person
  "A person who answers the questions of the setup."
  (:require [clojure.string :as str]))

(defn asker
  "Gives these answers in turn: the start of a label or a text to type, :back, or
  :stop. Every form that was shown is in the atom shown."
  [shown answers]
  (let [left (atom answers)]
    {:form! (fn [{:keys [items] :as form}]
              (swap! shown conj form)
              (let [[[answer]] (swap-vals! left rest)]
                (cond (nil? answer) (throw (ex-info (str "No answer for: " (:title form) " " (:problem form)) {:unanswered true}))
                      (keyword? answer) answer
                      items {:value (:value (or (first (filter #(str/starts-with? (:label %) answer) items))
                                                (throw (AssertionError. (str (pr-str answer) " is not in " (mapv :label items))))))}
                      :else {:value answer})))
     :during! (fn [_ run!] [(run! identity)])}))
