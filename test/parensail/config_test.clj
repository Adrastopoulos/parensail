(ns parensail.config-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.config :as config]))

(deftest credentials-for-the-environment-endpoint-never-follow-a-profile-switch
  (let [env {"PARENSAIL_API_KEY" "env-only" "PARENSAIL_BASE_URL" "https://example.org/v1"
             "PARENSAIL_MODEL" "env-model" "OTHER_KEY" "other-only"}
        settings {:provider :b
                  :providers {:a {:base-url "http://localhost:9000/v1"}
                              :b {:base-url "https://example.net/v1" :protocol :anthropic-messages
                                  :api-key-env "OTHER_KEY"}}}
        profile #(config/settings settings % env)
        connection #(config/connection-options (profile %) env)]
    (is (= "env-only" (:api-key (connection {}))))
    (is (= "https://example.org/v1" (:base-url (connection {}))))
    (is (= "https://example.net/v1" (get-in (config/settings settings {} {}) [:profile :base-url])))
    (is (nil? (:api-key (connection {:provider "a"}))))
    (is (= "other-only" (:api-key (connection {:provider "b"}))))
    (is (= :anthropic-messages (:protocol (connection {:provider "b"}))))
    (is (= "chosen" (:model (profile {:model "chosen"}))))
    (is (thrown? Exception (connection {:provider "missing"})))
    (is (thrown? Exception (config/connection-options (profile {:provider "b"}) {})))))

(deftest discovery-home-is-absolute-and-optional
  (let [home (.getAbsoluteFile (io/file "synthetic-home"))
        env {"HOME" (str home)}
        fallback (io/file (System/getProperty "user.home"))]
    (is (= home (:user-home (config/settings {} {} env))))
    (doseq [env [{} {"HOME" "relative"} {"HOME" ""}]]
      (is (= fallback (:user-home (config/settings {} {} env)))))
    (is (nil? (:user-home (config/settings {:guidance-dir (str home)} {} env))))))
