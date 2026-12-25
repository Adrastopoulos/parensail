(ns parensail.commands.find-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.core :refer [with-core]]
            [parensail.project :as project]
            [parensail.search :as search]
            [parensail.terminal :as term])
  (:import [java.io ByteArrayInputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private registry (commands/registry builtins/all false))

(defn- invoke [root input]
  (let [pending (atom nil)
        context {:registry registry :busy? true :settings {:workspace root}
                 :say identity :inspect! #(reset! pending %)}
        [command arg] (commands/parse input)
        result (commands/dispatch! context command arg)]
    (if-let [run @pending]
      (with-redefs [term/browse! (fn [_ title body] [title body])
                    term/note! (fn [_ message] [message])]
        (with-core {:workspace root} run))
      result)))

(deftest discovery-and-display
  (is (= (commands/help registry "/find") (invoke nil "/find   ")))
  (let [record (str "a\nb\u001b" \u0000 2 \u0000 3 \u0000 "é.*\u009b\u2028\n")
        rows (fn [n] (ByteArrayInputStream. (.getBytes (apply str (repeat n record)) "UTF-8")))]
    (with-redefs [project/search (fn [n query] (search/read-matches (rows n) query))]
      (let [[full body] (invoke 32 "/find .*")
            [cut clipped] (invoke 33 "/find .*")]
        (is (not= full cut))
        (is (= body clipped))
        (is (= 32 (count (str/split-lines body))))
        (is (str/includes? body ":2:3"))
        (is (str/includes? body "é.*"))
        (is (not (re-find #"[\u001b\u009b\u2028]" body)))))))

(deftest literal-project-search
  (let [root (.toFile (Files/createTempDirectory "find" (make-array FileAttribute 0)))
        source (io/file root "a\nb.txt")]
    (try
      (spit source "ordinary\né.*\n")
      (let [[_ body] (invoke root "/find .*")
            [empty-title empty-body] (invoke root "/find absent")]
        (is (= 1 (count (str/split-lines body))))
        (is (str/includes? body "b.txt:2:3"))
        (is (str/includes? empty-title "0"))
        (is (nil? empty-body)))
      (finally (io/delete-file source true) (io/delete-file root)))))
