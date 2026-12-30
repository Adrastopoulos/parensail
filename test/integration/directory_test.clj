(ns integration.directory-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]
            [support.http :as http]
            [parensail.session.core :as session]
            [parensail.workspace.directory :as workspace])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-folders [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "switch-chat" (make-array FileAttribute 0))))
        settings {:save? true :interactive? true :global-resume? true :model "alpha" :event! identity
                  :state-dir (io/file root "state") :guidance-dir (io/file root "guidance")}
        folder #(assoc settings :workspace (str (doto (io/file root %) .mkdir)))]
    (try (f (folder "a") (folder "b"))
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(deftest a-directory-change-preserves-the-chat-and-lock-but-replaces-worker-guidance-and-grants
  (with-folders
    (fn [a b]
      (spit (io/file (:workspace a) "AGENTS.md") "folder-a-only")
      (spit (io/file (:workspace b) "AGENTS.md") "folder-b-only")
      (http/with-provider :openai-chat [(answer "First reply.") (answer "Second reply.")]
        (fn [conn requests]
          (let [current (atom (session/open-session (assoc a :connection conn :commands true
                                                           :web {:search {:server :engine :tool "find"}} :mcp {:engine {:command "/unavailable"}}
                                                           :allow ["WebSearch" "Bash(echo no)"] :deny ["Bash(rm *)"]
                                                           :model-override "alpha" :approve (constantly false))))
                id (:id @current)]
            (try
              (session/set-model! @current "beta")
              (session/set-effort! @current "high")
              (session/add-read! @current (:workspace b))
              (session/evaluate! @current "(def original 17)")
              ((:prompt! @current) "Carry my context.")
              (is (thrown-with-msg? Exception #"outside" (session/move! @current (assoc b :workspace (str (:state-dir a))))))
              (is (= "17" (session/evaluate! @current "original")))
              (let [opts (workspace/change (:settings @current) (:workspace b))]
                (swap! current session/move! opts))
              (is (= 1 (count @requests)))
              (is (= [id "beta" "high" (:workspace b)] ((juxt :id :model :effort :workspace) (session/info @current))))
              (is (thrown-with-msg? Exception #"in use" (history/open-session a id)))
              (is (= [{:deny ["Bash(rm *)"]} 0 0] ((juxt :permission-rules :allowed-now :extra-read-paths) (session/capabilities @current))))
              (is (= "nil" (session/evaluate! @current "(resolve 'original)")))
              (is (= (:workspace b) (edn/read-string (session/evaluate! @current "(.getCanonicalPath (io/file \".\"))"))))
              ((:prompt! @current) "Finish.")
              (let [[system & history] (get-in (peek @requests) [:body :messages])]
                (is (str/includes? (:content system) "folder-b-only"))
                (is (not (str/includes? (:content system) "folder-a-only")))
                (is (= ["Carry my context." "First reply." "Finish."] (mapv :content history))))
              (is (= (:workspace b) (:workspace (history/locate a id))))
              (finally ((:close! @current))))
            (with-open [stored (history/open-session b id)]
              (is (= "Second reply." (:content (peek (:messages (:snapshot stored)))))))))))))

(deftest a-directory-change-after-the-worker-died-does-not-strand-the-journal-lock
  (with-folders
    (fn [a b]
      (let [id (with-open [new-chat (history/open-session a nil)]
                 (history/save! new-chat {:model "alpha" :messages [{:role "user" :content "hello"}]})
                 (:id new-chat))
            s (session/open-session (assoc a :resume id))]
        (session/evaluate! s "1")
        (.waitFor (.destroyForcibly ^Process (:process @(:worker s))))
        (is (thrown? Exception (session/evaluate! s "2")))
        (let [moved (session/move! s (workspace/change (:settings s) (:workspace b)))]
          (is (= "3" (session/evaluate! moved "3")))
          ((:close! moved)))
        (.close ^java.io.Closeable (history/open-session b id))))))

(deftest an-ephemeral-conversation-can-move-without-touching-storage
  (with-folders
    (fn [a b]
      (let [s (session/open-session (assoc a :save? false))
            moved (session/move! s (workspace/change (:settings s) (:workspace b)))]
        (try (is (= (:id s) (:id moved)))
             (is (not (contains? (:operations moved) "session/history")))
             (is (not (.exists (:state-dir a))))
             (finally ((:close! moved))))))))

(deftest the-agent-can-inspect-another-live-conversation-only-with-explicit-consent
  (with-folders
    (fn [a b]
      (with-open [other (history/open-session a nil)]
        (history/save! other {:model "other" :messages [{:role "user" :content "remember the statement"}
                                                        {:role "tool" :content "hidden detail" :skipped? true}
                                                        {:role "assistant" :content "confirmed"}]})
        (let [selector (subs (:id other) 0 8)
              history (str "(session/history " (pr-str selector) ")")
              answers (atom [])
              s (session/open-session (assoc b :approve #(do (swap! answers conj %) (> (count @answers) 1))))]
          (try
            (is (thrown-with-msg? Exception #"declined" (session/evaluate! s history)))
            (is (= [selector] (mapv :read-session @answers)))
            (let [text (session/evaluate! s history)]
              (is (str/includes? text "remember the statement"))
              (is (str/includes? text "confirmed"))
              (is (not (str/includes? text "hidden detail"))))
            (is (str/includes? (session/evaluate! s (str "(session/history " (pr-str selector) " 1 9)")) "the statement"))
            (is (= 3 (count @answers)))
            (is (empty? (:messages @(:state s))))
            (is (= [(:id other)] (map :id (history/all-recent b))))
            (finally ((:close! s))))
          (let [auto (session/open-session (assoc b :auto true :approve (fn [_] (throw (AssertionError. "asked")))))]
            (try (is (str/includes? (session/evaluate! auto history) "unattended"))
                 (finally ((:close! auto))))))))))
