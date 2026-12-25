(ns parensail.mcp.server
  "A small MCP server. The tests run it as a child process and behind HTTP."
  (:require [clojure.data.json :as json])
  (:import [java.lang ProcessHandle]))

(defn- tool [name]
  {:name name :description (str "Runs " name) :inputSchema {:type "object" :properties {"a b" {:type "string"}}}})

(defn- call-tool [{:strs [name arguments]}]
  (case name
    "echo" {:content [{:type "text" :text (json/write-str arguments)}] :structuredContent arguments}
    "refuse" {:content [{:type "text" :text "no"}] :isError true}
    "picture" {:content [{:type "text" :text "drawn"}
                         {:type "image" :mimeType "image/png" :data (arguments "png")}
                         {:type "image" :mimeType "image/png" :data "bm90IGFuIGltYWdl"}]}
    "pid" {:content [] :structuredContent {:pid (.pid (ProcessHandle/current))}}
    "hang" (Thread/sleep 60000)
    "environment" {:content [] :structuredContent {:env (into {} (System/getenv))}}
    "crash" (do (binding [*out* *err*] (println "crashed near" (System/getenv "DEST")))
                (System/exit 3))))

(defn respond
  "Returns the JSON-RPC response to a request, or nil for a notification."
  [{:strs [id method params]}]
  (when id
    (let [result (case method
                   "initialize" {:protocolVersion (params "protocolVersion")
                                 :capabilities {:tools {}}
                                 :serverInfo {:name "test" :version "1"}}
                   "tools/list" (if (get params "cursor")
                                  {:tools [(tool "refuse")]}
                                  {:tools [(tool "echo")] :nextCursor "second"})
                   "tools/call" (call-tool params))]
      {:jsonrpc "2.0" :id id :result result})))

(defn -main [& _]
  (println "listening")
  (doseq [line (line-seq (java.io.BufferedReader. *in*))]
    (when-let [response (respond (json/read-str line))]
      (println (json/write-str response)))))
