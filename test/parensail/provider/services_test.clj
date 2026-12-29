(ns parensail.provider.services-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [parensail.provider.services :as services]
            [support.http :as http]))

(defn- first-choice [service entries]
  (http/with-provider :openai-chat [(http/respond 200 {} (json/write-str {:data entries}))]
    (fn [{:keys [base-url]} _]
      (let [[{:keys [id default?]} & others] (services/models (assoc service :protocol :openai-chat :base-url base-url) nil)]
        (is (not-any? :default? others))
        (when default? id)))))

(deftest the-default-comes-from-what-the-service-tells
  (let [day 86400]
    (is (= "m-2" (first-choice {} [{:id "m-1" :created day} {:id "m-2-fast" :created (+ 10 (* 9 day))} {:id "m-2" :created (* 9 day)} {:id "m-image-3" :created (* 12 day)}])))
    (is (= "new" (first-choice {} [{:id "old" :created_at "2025-01-01T00:00:00Z"} {:id "new" :created_at "2026-01-01T00:00:00Z"}])))
    (is (= "b" (first-choice {} [{:id "a" :created 2 :supported_parameters ["temperature"]} {:id "b" :created 1 :supported_parameters ["tools"]}])))
    (is (= "b" (first-choice {} [{:id "a" :created (* 9 day) :shutdown_date "2027-01-01"} {:id "b" :created 1}])))
    (is (= "a" (first-choice {:ranked? true} [{:id "a" :created 1} {:id "b" :created (* 9 day)}])))
    (is (= "only-embed" (first-choice {} [{:id "only-embed"}])))
    (is (nil? (first-choice {} [{:id "a" :capabilities {:function_calling false}}])))))

(deftest a-local-server-tells-which-models-call-tools
  (http/with-provider :openai-chat (repeat (fn [exchange]
                                             ((http/respond 200 {} (if-let [{:keys [model]} (:body http/*request*)]
                                                                     (json/write-str {:capabilities (if (= "plain" model) ["completion"] ["completion" "tools"])})
                                                                     "{\"data\":[{\"id\":\"plain\",\"created\":9},{\"id\":\"able\",\"created\":1}]}"))
                                              exchange)))
    (fn [{:keys [base-url]} _]
      (is (= [["able" "default"] ["plain" "cannot call tools"]]
             (map (juxt :id :detail) (services/models {:protocol :openai-chat :base-url base-url :more {:base-url base-url :path "/show" :each :model}} nil)))))))
