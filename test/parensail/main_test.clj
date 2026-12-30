(ns parensail.main-test
  "The exit code and the output that scripts get."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [parensail.main :as main]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.ui.glass :as glass])
  (:import [java.io StringWriter]))

(def ^:private chat {:id "a" :state "idle" :title "Check the total" :workspace "/work"})

(defn- run
  "The exit code, the output and the errors of a command line."
  [& args]
  (with-redefs [glass/able? (constantly false)
                peers/conditions (constantly [chat])]
    (binding [*out* (StringWriter.) *err* (StringWriter.)]
      (let [exit (apply main/start args)]
        [exit (str *out*) (str *err*)]))))

(deftest scripts-can-list-open-chats
  (let [[exit out err] (run "status")]
    (is (= [0 ""] [exit err]))
    (is (= [chat] (map #(json/read-str % :key-fn keyword) (str/split-lines out)))))
  (let [[exit out err] (run "chats")]
    (is (= [0 ""] [exit err]))
    (is (str/includes? out (:title chat)))))

(deftest a-list-of-chats-refuses-what-it-would-ignore
  (are [args] (let [[exit out err] (apply run args)]
                (and (= [1 ""] [exit out]) (str/starts-with? err "parensail: ")))
    ["status" "42"]
    ["chats" "42"]
    ["status" "--auto"]
    ["--auto" "status"]
    ["chats" "--saved" "42"]
    ["status" "--eval" "42"]))
