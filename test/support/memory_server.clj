(ns support.memory-server
  "A small MCP server for the notes of a team. Its tools take and answer what those of
  Hindsight do. Its argument is the file with the notes."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private tools
  {"retain" #{"content" "context"} "recall" #{"query" "types" "budget" "max_tokens"}
   "list_memories" #{"limit"} "invalidate_memory" #{"memory_id" "reason"}})

(defn- notes [file] (if (.exists (io/file file)) (edn/read-string (slurp file)) []))

(defn- words [text] (set (re-seq #"\w{4,}" (str/lower-case text))))

(defn- call [file name {:strs [content context query limit memory_id] :as arguments}]
  (if-let [unknown (seq (remove (tools name #{}) (keys arguments)))]
    {:error (str "Unexpected arguments: " (str/join ", " unknown))}
    (let [known (notes file)
          valid (filter #(= "valid" (:state %)) known)]
      (case name
        "retain" (do (spit file (pr-str (conj known {:id (str (random-uuid)) :text content :context context :state "valid"
                                                     :mentioned_at "2026-01-02T03:04:05+00:00"})))
                     {:status "accepted" :operation_id "1"})
        "recall" {:results (filter #(some (words query) (words (:text %))) valid)}
        "list_memories" {:items (take limit (reverse known)) :total (count known)}
        "invalidate_memory" (if (some #(= memory_id (:id %)) valid)
                              (do (spit file (pr-str (mapv #(cond-> % (= memory_id (:id %)) (assoc :state "invalidated")) known)))
                                  {:id memory_id :state "invalidated"})
                              {:error (str "Memory '" memory_id "' not found")})))))

(defn- respond [file {:strs [id method params]}]
  (when id
    {:jsonrpc "2.0" :id id
     :result (case method
               "initialize" {:protocolVersion (params "protocolVersion") :capabilities {:tools {}} :serverInfo {:name "notes" :version "1"}}
               "tools/list" {:tools (for [name (keys tools)] {:name name :inputSchema {:type "object"}})}
               "tools/call" (let [answer (call file (params "name") (params "arguments"))]
                              {:content [{:type "text" :text (json/write-str answer)}] :structuredContent answer}))}))

(defn -main [file]
  (doseq [line (line-seq (io/reader *in*))]
    (when-let [response (respond file (json/read-str line))]
      (println (json/write-str response)))))
