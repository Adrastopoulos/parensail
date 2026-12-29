(ns parensail.handoff-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.protocol.acp :as acp]
            [parensail.session.history :as history]
            [parensail.session.core :as session])
  (:import [java.io StringWriter]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; Run the actual session/load handler synchronously, without a transport or model.
(defn- load-updates [settings id]
  (let [out (StringWriter.)
        sessions (atom {})
        connection {:out out :initialized? (volatile! true) :sessions sessions
                    :open-session #(session/open-session (merge settings %))}]
    (try
      ((#'acp/prepare connection "session/load" {"sessionId" id "cwd" (:workspace settings)}))
      (mapv #(get-in (json/read-str % :key-fn keyword) [:params :update])
            (str/split-lines (str out)))
      (finally (doseq [s (vals @sessions)] ((:close! @s)))))))

(defn- save-and-close [settings snapshots]
  (with-open [store (history/open-session settings nil)]
    (doseq [snapshot snapshots] (history/save! store (assoc snapshot :model "offline")))
    (:id store)))

(deftest load-preserves-the-latest-request-across-checkpoints
  (let [dir (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "handoff-" (make-array FileAttribute 0)))
        workspace (io/file dir "project")
        settings {:workspace (.getCanonicalPath workspace) :state-dir (io/file dir "state") :read-only? true}
        prompt "Check the second shard before reporting."
        prior [{:role "user" :content "Check the first shard."}
               {:role "assistant" :content "First shard passed."}]
        pending {:messages prior :pending prompt :interrupted? true}
        running (conj prior {:role "user" :content prompt}
                      {:role "assistant" :content "" :tool_calls
                       [{:id "check" :type "function" :function {:name "repl" :arguments "{\"code\":\"(+ 1 1)\"}"}}]})
        interrupted {:messages (conj running {:role "tool" :tool_call_id "check" :skipped? true
                                              :content "Interrupted. Inspect the workspace before retrying; effects may be partial."})
                     :interrupted? true}
        completed {:messages (conj running {:role "tool" :tool_call_id "check" :content "2"}
                                   {:role "assistant" :content "Second shard passed."})
                   :interrupted? false}]
    (try
      (.mkdir workspace)
      (doseq [[stage saves status] [[:before-reply [pending] nil]
                                    [:during-tool [pending interrupted] "failed"]
                                    [:completed [pending interrupted completed] "completed"]]]
        (testing (name stage)
          (let [id (save-and-close settings saves)
                snapshot (with-open [store (history/open-session settings id)] (:snapshot store))
                updates (load-updates settings id)]
            (when (= stage :before-reply)
              (is (= ["user_message_chunk" "agent_message_chunk" "user_message_chunk"]
                     (mapv :sessionUpdate updates))))
            (is (= (:pending (peek saves)) (:pending snapshot)))
            (is (= (:interrupted? (peek saves)) (:interrupted? snapshot)))
            (is (= (if (= stage :completed) ["2"] [])
                   (mapv :result (history/recent-cells (:messages snapshot)))))
            (is (= status (some :status (filter #(= "tool_call_update" (:sessionUpdate %)) updates))))
            (is (= ["Check the first shard." prompt]
                   (mapv #(get-in % [:content :text])
                         (filter #(= "user_message_chunk" (:sessionUpdate %)) updates)))))))
      (finally (run! io/delete-file (reverse (file-seq dir)))))))
