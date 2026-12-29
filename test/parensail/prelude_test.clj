(ns parensail.prelude-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.image :as image]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest opening-and-resuming-do-not-run-user-code-but-the-first-request-has-the-helpers
  (let [root (.toFile (Files/createTempDirectory "helpers" (make-array FileAttribute 0)))
        project (doto (io/file root "workspace") .mkdir)
        mark (io/file project "loads")
        answer (http/sse {:choices [{:delta {:content "OK"} :finish_reason "stop"}]} "[DONE]")]
    (try
      (http/with-provider :openai-chat [answer answer]
        (fn [connection requests]
          (let [opts {:init "(spit \"loads\" \"x\" :append true) (defn zoom [v] (* 2 v))"
                      :model "a" :connection connection :workspace project :state-dir (io/file root "state")
                      :event! identity :save? true :interactive? true}
                s (session/open-session opts)
                _ (session/warm! s)
                early @(:process @(:spare s))]
            (try
              (Thread/sleep 1000)
              (is (not (.exists mark)))
              (session/prompt! s "Use the configured functions.")
              (is (identical? early @(:worker s)))
              (is (str/includes? (get-in @requests [0 :body :messages 0 :content]) "zoom"))
              (is (= "42" (session/evaluate! s "(zoom 21)")))
              (session/prompt! s "Another question")
              (is (= "x" (slurp mark)))
              (finally ((:close! s))))
            (let [resume (session/open-session (assoc opts :resume (:id s)))]
              (try
                (is (= "x" (slurp mark)))
                (is (= "12" (session/evaluate! resume "(zoom 6)")))
                (is (= "xx" (slurp mark)))
                (finally ((:close! resume))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-path-that-is-allowed-after-the-repl-started-can-be-read-in-the-first-cell
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "early" (make-array FileAttribute 0))))
        file (io/file root "notes")
        s (session/open-session {:workspace (doto (io/file root "workspace") .mkdir) :event! identity})]
    (try
      (spit file "seen")
      (session/warm! s)
      (session/add-read! s (str file))
      (is (= "\"seen\"" (session/evaluate! s (str "(slurp " (pr-str (str file)) ")"))))
      (finally ((:close! s))
               (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-cold-script-can-use-its-helpers-in-the-first-cell
  (let [answer (http/sse {:choices [{:delta {:content "OK"} :finish_reason "stop"}]} "[DONE]")
        cell (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "a" :function {:name "repl" :arguments "{\"code\":\"(zoom 21)\"}"}}]}
                                   :finish_reason "tool_calls"}]} "[DONE]")]
    (http/with-provider :openai-chat [cell answer]
      (fn [connection requests]
        (let [live (image/open {:no-history true})
              s (session/open-session {:connection connection :model "a" :image live :init "(defn zoom [n] (* 2 n))"
                                       :event! identity :prompt "calculate" :yes true :workspace "." :no-history true})]
          (try
            (session/prompt! s "calculate")
            (is (str/includes? (get-in @requests [0 :body :messages 0 :content]) "zoom"))
            (is (= "42" (:content (peek (get-in @requests [1 :body :messages])))))
            (finally ((:close! s)) (image/close! live))))))))

(deftest failed-initialization-never-sends-a-prompt-to-the-provider
  (http/with-provider :openai-chat []
    (fn [connection requests]
      (let [session (session/open-session {:init "(throw (ex-info \"bad prelude\" {}))"
                                           :connection connection :workspace "." :model "a" :event! identity})]
        (try
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bad prelude" (session/prompt! session "private")))
          (is (empty? @requests))
          (is (= "private" (:pending @(:state session))))
          (finally ((:close! session))))))))
