(ns integration.a2a-kit
  "Runs the official test kit against the server of a chat. A small script plays
  the agent, because the kit tests the protocol and not a model."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.protocol.a2a :as a2a]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.protocol.a2a.sdk :as sdk])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- play!
  "Does what the ID of a message asks for."
  [{:keys [chat] :as post}]
  (let [{:keys [id]} (a2a/claim! post)
        {:keys [messages]} (sdk/task @(:server @chat) id)
        wanted? #(str/includes? (:id (first messages)) %)]
    (when (wanted? "resubscribe") (Thread/sleep 4000))
    (if (and (wanted? "input-required") (= 1 (count messages)))
      (a2a/end! post id :asked "Which one?")
      (a2a/end! post id :completed (if (wanted? "artifact-text") "Generated text content" "Hello from TCK")))))

(defn- run-kit! [kit level url token]
  (let [command ["uv" "run" "./run_tck.py" "--sut-host" url "--transport" "jsonrpc" "--level" level "--" "-p" "a2a_kit"]
        process (doto (ProcessBuilder. ^java.util.List command) (.directory (io/file kit)) .inheritIO)]
    (doto (.environment process)
      (.put "PYTHONPATH" (.getAbsolutePath (io/file "test/integration")))
      (.put "PYTHONDONTWRITEBYTECODE" "1")
      (.put "A2A_TOKEN" token))
    (.waitFor (.start process))))

(defn -main [kit level]
  (let [^File state (.toFile (Files/createTempDirectory "a2a-kit" (make-array FileAttribute 0)))
        opened (promise)
        {:keys [chat url close!] :as post} (a2a/open {:state-dir state} (fn [_] (future (play! @opened))))]
    (deliver opened post)
    (a2a/serve! post {:id (str (random-uuid)) :settings {:workspace "/"} :state (atom {}) :background (atom {:entries {}})})
    (let [status (run-kit! kit level url (peers/token (:secret @chat) "kit"))]
      (close!)
      (run! io/delete-file (reverse (file-seq state)))
      (System/exit status))))
