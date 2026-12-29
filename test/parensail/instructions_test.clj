(ns parensail.instructions-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-personal-condition-holds-the-first-matching-cell-before-any-write
  (let [root (.toFile (Files/createTempDirectory "sail-conditions" (make-array FileAttribute 0)))
        workspace (doto (io/file root "workspace") .mkdir)
        global (io/file root "config")
        rule (io/file global "rules/changes.md")
        call (fn [id] (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id id :function
                                                                  {:name "repl" :arguments (json/write-str {:code "(spit \"file\" \"x\" :append true)"})}}]}
                                            :finish_reason "tool_calls"}]} "[DONE]"))]
    (try
      (io/make-parents rule)
      (spit rule "---\ncondition: ['spit', 'write']\n---\nConsider the destination.")
      (http/with-provider :openai-chat
        [(call "first") (call "second") (http/sse {:choices [{:delta {:content "done"} :finish_reason "stop"}]} "[DONE]")]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace workspace :guidance-dir global
                                         :full true :event! identity :model "test"})]
            (try
              (session/prompt! s "Write once")
              (is (str/includes? (:content (peek (get-in @requests [1 :body :messages]))) "Consider the destination."))
              (is (= "x" (slurp (io/file workspace "file"))))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest read-only-agents-see-scoped-guidance-and-load-bodies-only-as-requested
  (let [root (.toFile (Files/createTempDirectory "sail-rules" (make-array FileAttribute 0)))
        workspace (io/file root "repo")
        global (io/file root "config")
        tool (fn [code] (http/sse {:choices [{:delta {:tool_calls [{:index 0 :id "r" :function
                                                                    {:name "repl" :arguments (json/write-str {:code code})}}]}
                                              :finish_reason "tool_calls"}]} "[DONE]"))]
    (try
      (doseq [[file text] [[(io/file global "AGENTS.md") "global workflow"]
                           [(io/file workspace "AGENTS.md") "workspace policy"]
                           [(io/file workspace "lib/AGENTS.md") "library-only convention"]
                           [(io/file workspace ".agents/skills/verify/SKILL.md")
                            "---\nname: verify\ndescription: Run checks\n---\nlazy skill body"]]]
        (io/make-parents file)
        (spit file text))
      (http/with-provider :openai-chat
        [(tool "(project/instructions \"lib\")") (tool "(skill/load \"verify\")")
         (http/sse {:choices [{:delta {:content "done"} :finish_reason "stop"}]} "[DONE]")]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace workspace :guidance-dir global
                                         :read-only? true :event! identity :model "test"})]
            (try
              (session/prompt! s "Review lib")
              (let [[first-turn second-turn last-turn] (map #(get-in % [:body :messages]) @requests)
                    system (:content (first first-turn))]
                (is (re-find #"(?s)global workflow.*workspace policy" system))
                (is (str/includes? system "Run checks"))
                (is (not (re-find #"lazy skill body|library-only convention" system)))
                (is (str/includes? (:content (peek second-turn)) "library-only convention"))
                (is (str/includes? (:content (peek last-turn)) "lazy skill body")))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-call-whose-arguments-were-cut-off-runs-nothing-and-the-model-hears-of-it
  (let [root (.toFile (Files/createTempDirectory "sail-cut" (make-array FileAttribute 0)))
        workspace (doto (io/file root "workspace") .mkdir)]
    (try
      (http/with-provider :anthropic-messages
        [(http/sse {:type "content_block_start" :index 0 :content_block {:type "tool_use" :id "cut" :name "repl" :input {}}}
                   {:type "content_block_delta" :index 0
                    :delta {:type "input_json_delta" :partial_json "{\"title\":\"Write\",\"code\":\"(spit \\\"file\\\" 1)"}}
                   {:type "message_delta" :delta {:stop_reason "tool_use"}}
                   {:type "message_stop"})
         (http/sse {:type "content_block_start" :index 0 :content_block {:type "text" :text "done"}}
                   {:type "message_delta" :delta {:stop_reason "end_turn"}}
                   {:type "message_stop"})]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace workspace :full true :event! identity :model "test"})]
            (try
              (session/prompt! s "Write once")
              (is (str/includes? (json/write-str (peek (get-in @requests [1 :body :messages]))) "Invalid tool call"))
              (is (not (.exists (io/file workspace "file"))))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
