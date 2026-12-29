(ns parensail.acp-listing-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.protocol.acp :as acp]
            [parensail.session.history :as history]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Instant]))

(defn- request [list-sessions params]
  (let [input (str/join "\n" (map json/write-str
                                  [{:jsonrpc "2.0" :id 1 :method "initialize" :params {:protocolVersion 1}}
                                   {:jsonrpc "2.0" :id 2 :method "session/list" :params params}
                                   {:jsonrpc "2.0" :id 3 :method "session/fork" :params {}}]))
        output (with-in-str input
                 (with-out-str
                   (acp/serve! session/open-session :list-sessions list-sessions)))]
    (into {} (for [line (str/split-lines output)
                   :let [reply (json/read-str line :key-fn keyword)]]
               [(:id reply) reply]))))

(deftest listing-is-opt-in
  (let [replies (request nil {})]
    (is (not (contains? (get-in replies [1 :result :agentCapabilities :sessionCapabilities]) :list)))
    (is (not (contains? (get-in replies [1 :result :agentCapabilities :sessionCapabilities]) :fork)))
    (is (= -32601 (get-in replies [3 :error :code])))
    (is (= -32601 (get-in replies [2 :error :code])))))

(deftest an-ephemeral-client-cannot-list-or-replay-even-a-known-id
  (let [input (str/join "\n" (map json/write-str
                                  [{:jsonrpc "2.0" :id 1 :method "initialize" :params {:protocolVersion 1}}
                                   {:jsonrpc "2.0" :id 2 :method "session/list" :params {}}
                                   {:jsonrpc "2.0" :id 5 :method "session/fork"
                                    :params {:sessionId (str (random-uuid)) :cwd (System/getProperty "user.dir")}}
                                   {:jsonrpc "2.0" :id 4 :method "session/resume"
                                    :params {:sessionId (str (random-uuid)) :cwd (System/getProperty "user.dir")}}
                                   {:jsonrpc "2.0" :id 3 :method "session/load"
                                    :params {:sessionId (str (random-uuid)) :cwd (System/getProperty "user.dir")}}]))
        output (with-in-str input
                 (with-out-str (acp/serve! session/open-session :list-sessions history/recent :fork? true :no-history true)))
        replies (into {} (for [line (str/split-lines output)
                               :let [msg (json/read-str line :key-fn keyword)]]
                           [(:id msg) msg]))]
    (is (false? (get-in replies [1 :result :agentCapabilities :loadSession])))
    (is (nil? (get-in replies [1 :result :agentCapabilities :sessionCapabilities :list])))
    (is (not (contains? (get-in replies [1 :result :agentCapabilities :sessionCapabilities]) :resume)))
    (is (not (contains? (get-in replies [1 :result :agentCapabilities :sessionCapabilities]) :fork)))
    (doseq [id [2 3 4 5]]
      (is (= -32601 (get-in replies [id :error :code]))))))

(deftest list-saved-sessions
  (let [dir (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "listing-" (make-array FileAttribute 0)))
        workspace (io/file dir "project")
        cwd (.getCanonicalPath workspace)
        settings {:workspace cwd :state-dir (io/file dir "state")}
        recent (fn [path] (history/recent (assoc settings :workspace (or path cwd))))
        page (fn [params] (get-in (request recent params) [2 :result]))]
    (try
      (.mkdir workspace)
      (let [empty-replies (request recent {})]
        (is (= {} (get-in empty-replies [1 :result :agentCapabilities :sessionCapabilities :list])))
        (is (= {:sessions []} (get-in empty-replies [2 :result]))))
      (dotimes [i 21]
        (when (= i 20)
          (let [full-page (page {:cwd cwd})]
            (is (= 20 (count (:sessions full-page))))
            (is (not (contains? full-page :nextCursor)))))
        (with-open [store (history/open-session settings nil)]
          (history/save! store {:messages [] :model "offline" :pending (str "Investigate shard " i)})))
      (let [expected (mapv (fn [{:keys [id title updated-at]}]
                             {:sessionId id :title title :cwd cwd :updatedAt (str (Instant/ofEpochMilli updated-at))})
                           (history/recent settings))
            first-page (page {:cwd (str cwd "/.")})
            cursor (:nextCursor first-page)
            last-page (page {:cwd cwd :cursor cursor})]
        (is (string? cursor))
        (is (= (subvec expected 0 20) (:sessions first-page)))
        (is (= {:sessions (subvec expected 20)} last-page))
        (is (= (or (System/getProperty "parensail.workspace") (System/getProperty "user.dir"))
               (get-in (page {}) [:sessions 0 :cwd])))
        (is (= cwd (get-in (request (fn [path] (map #(assoc % :cwd cwd) (recent path))) {})
                           [2 :result :sessions 0 :cwd]))))
      (let [other (io/file dir "other")]
        (.mkdir other)
        (is (= {:sessions []} (page {:cwd (.getCanonicalPath other)}))))
      (doseq [params [{:cwd "relative"} {:cwd 1} {:cursor 1} {:cursor ""} {:cursor "invalid"}
                      {:cursor (str (random-uuid))}]]
        (is (= -32602 (get-in (request recent params) [2 :error :code])) (str params)))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))
