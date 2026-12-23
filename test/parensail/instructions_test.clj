(ns parensail.instructions-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.provider.http :as http]
            [parensail.session :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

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
