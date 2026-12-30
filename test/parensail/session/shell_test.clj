(ns parensail.session.shell-test
  "A line after ! runs with the rights of the person, and only they can type one."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.image :as image]
            [parensail.server :as server]
            [parensail.session.core :as session]
            [parensail.ui.glass :as glass]
            [support.http :as http])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent LinkedBlockingQueue]))

(defn- with-session
  "Calls f with a session, its folder and the operation of the core that runs a line."
  [options f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "shell" (make-array FileAttribute 0))))]
    (try
      (let [s (session/open-session (merge {:workspace (str root) :interactive? true :event! identity
                                            :approve (fn [_] (throw (AssertionError. "asked")))} options))
            operations (#'server/operations {:current (atom s) :settings {} :peer (atom nil) :image nil :glass nil
                                             :confirmed (atom #{}) :windows (atom {})})]
        (try (f s root (:shell operations))
             (finally ((:close! s)))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-shell-line-runs-outside-the-sandbox-without-a-question-and-the-model-hears-of-it-once
  (let [answer (http/sse {:choices [{:delta {:content "OK"} :finish_reason "stop"}]} "[DONE]")
        outside (.toFile (Files/createTempFile "outside" "" (make-array FileAttribute 0)))]
    (try
      (http/with-provider :openai-chat [answer answer]
        (fn [connection requests]
          (with-session {:connection connection :model "m"}
            (fn [s _ shell]
              (let [sent (fn [n] (:content (peek (get-in @requests [n :body :messages]))))]
                (with-redefs [image/modified? (constantly false)]
                  (is (= {:exit 3 :out "one\ntwo\n"} (shell (str "echo one; echo two >&2; echo x > '" outside "'; exit 3"))))
                  (is (= "x\n" (slurp outside)))
                  (is (= 0 (:exit (shell "seq 100000; echo THE END")))))
                (session/prompt! s "What went wrong?")
                (is (str/starts-with? (sent 0) "What went wrong?"))
                (is (str/includes? (sent 0) "!echo one;"))
                (is (str/includes? (sent 0) "=> exit 3\none\ntwo"))
                (is (str/includes? (sent 0) "THE END"))
                (is (< (count (sent 0)) 6000) "only the end of a long output")
                (session/prompt! s "Thanks.")
                (is (= "Thanks." (sent 1))))))))
      (finally (io/delete-file outside)))))

(deftest changed-live-code-cannot-run-a-line-that-the-person-did-not-confirm
  (with-session {}
    (fn [_ root shell]
      (let [asked (atom [])]
        (with-redefs [image/modified? (constantly true), glass/ask! (fn [_ request] (swap! asked conj request) false)]
          (is (thrown-with-msg? Exception #"Declined" (shell "touch made")))
          (is (str/includes? (:widen (first @asked)) "touch made"))
          (is (not (.exists (io/file root "made")))))))))

(deftest a-read-only-session-and-the-policy-of-the-person-refuse-a-line
  (with-redefs [image/modified? (constantly false)]
    (with-session {:read-only? true}
      (fn [_ _ shell]
        (is (thrown-with-msg? Exception #"read-only session" (shell "true")))))
    (with-session {:command-policy (fn [{:keys [command]}] (when (and command (str/includes? command "touch")) "No touch."))}
      (fn [_ root shell]
        (is (thrown-with-msg? Exception #"No touch" (shell "touch made")))
        (is (not (.exists (io/file root "made"))))
        (is (thrown-with-msg? Exception #"Type a shell line" (shell " ")))))))

(deftest a-stop-ends-the-line-with-what-it-started-and-keeps-its-output
  (let [events (LinkedBlockingQueue.)]
    (with-redefs [image/modified? (constantly false)]
      (with-session {:event! #(.put events %)}
        (fn [s _ shell]
          (let [ended (promise)
                thread (Thread/startVirtualThread #(deliver ended (try (shell "echo $$; sleep 600") (catch Throwable e e))))
                next! (fn [type] (loop [] (let [event (.take events)] (if (= type (:type event)) (:text event) (recur)))))
                pid (parse-long (str/trim (next! :output)))]
            (.interrupt thread)
            (is (instance? InterruptedException (deref ended 20000 nil)))
            (is (= (str pid) (next! :notice)) "what it printed stays on the screen")
            (is (not (.isPresent (.filter (java.lang.ProcessHandle/of pid) (reify java.util.function.Predicate (test [_ p] (.isAlive ^java.lang.ProcessHandle p)))))))
            (is (str/includes? (first @(:typed s)) "stopped by the user"))))))))
