(ns parensail.image-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.image :as image]
            [parensail.image.store :as store]
            [parensail.agent.introspection :as introspection]
            [parensail.protocol.link :as link]
            [support.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent LinkedBlockingQueue]))

(defn- cell [id code]
  (http/sse {:choices [{:delta {:reasoning_content (str "private-" id)
                                :tool_calls [{:index 0 :id id :function {:name "repl" :arguments (json/write-str {:code code})}}]}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- with-session [responses settings f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "live-loop" (make-array FileAttribute 0))))
        settings (merge {:workspace (str (doto (io/file root "checkout") .mkdir)) :state-dir (io/file root "state")
                         :guidance-dir (io/file root "none") :model "m" :interactive? true :event! identity
                         :approve (constantly false)} settings)
        live (image/open settings)]
    (try
      (http/with-provider :openai-chat responses
        (fn [connection requests]
          (let [s (session/open-session (assoc settings :connection connection :image live))]
            (try (f s live requests)
                 (finally ((:close! s)))))))
      (finally
        (image/close! live)
        (run! io/delete-file (reverse (file-seq root)))))))

(defn- sent [requests n] (get-in @requests [n :body :messages]))

(defn- changed [name from to]
  (let [source (:source (introspection/source name))]
    (assert (str/includes? source from))
    (str/replace-first source from to)))

(defn- redefine [name source]
  (str "(self/redefine! " (pr-str name) " " (pr-str source) ")"))

(deftest the-agent-changes-its-own-loop-and-the-same-turn-continues-with-the-new-code
  (let [send (changed "parensail.agent.loop/send!" "(:description start)" "(str (:description start) \"\\nLIVE STEP\")")]
    (with-session [(cell "a" "(def kept 41)") (cell "b" (redefine "parensail.agent.loop/send!" send))
                   (cell "c" "(inc kept)") (answer "Done.") (answer "Again.")]
      {}
      (fn [s live requests]
        (session/prompt! s "Improve your loop.")
        (let [tools #(get-in @requests [% :body :tools 0 :function :description])]
          (is (= [false false true true] (mapv #(str/includes? (tools %) "LIVE STEP") (range 4)))))
        (is (= "42" (:content (last (sent requests 3)))))
        (is (= ["private-a" "private-b" "private-c"] (keep :reasoning_content (sent requests 3))))
        (is (= "Done." (:content (peek (:messages @(:state s))))))
        (is (= ["parensail.agent.loop/send!"] (:definitions (image/status live))))
        (session/prompt! s "Once more.")
        (is (str/includes? (get-in @requests [4 :body :tools 0 :function :description]) "LIVE STEP"))))))

(deftest a-chat-of-64-million-characters-runs-a-turn-and-resumes-in-a-new-process
  (with-session [(cell "a" "(+ 40 2)") (answer "First.") (answer "Second.") (answer "Third.")]
    {:save? true :context-windows {"m" 200000}}
    (fn [s _ requests]
      ;; Characters outside Latin-1 take the most memory, in the image and on the way there.
      (let [text (.repeat "→ 1234567" 11112)
            old (into [] (mapcat (fn [i] [{:role "user" :content (str "Question " i)} {:role "assistant" :content (str i text)}])) (range 640))
            spoken (fn [messages] (map :content (take-last 2 messages)))]
        (session/prompt! s "Start.")
        (swap! (:state s) update :messages into old)
        (session/prompt! s "Go on.")
        ((:close! s))
        (let [live-again (image/open (:settings s))
              resumed (session/open-session (assoc (:settings s) :image live-again :resume (:id s)))]
          (try
            (let [{:keys [messages]} @(:state resumed)]
              (is (= "Start." (:content (first messages))))
              (is (= ["Go on." "Second."] (spoken messages)))
              (is (< 64000000 (reduce + (map (comp count :content) messages)))))
            (session/prompt! resumed "Finish.")
            (is (= ["Finish." "Third."] (spoken (:messages @(:state resumed)))))
            (is (str/starts-with? (:content (last (sent requests 3))) "Finish."))
            (finally ((:close! resumed)) (image/close! live-again))))))))

(deftest a-change-that-fails-the-test-turn-never-reaches-the-running-loop
  (with-session [(answer "Still here.")] {}
    (fn [s live _]
      (doseq [[name source message]
              [["parensail.agent.loop/step" "(defn step [_ state] state)" #"did not finish|kept calling"]
               ["parensail.agent.loop/step" "(defn step [_ state] (assoc state :done? true))" #"tool call"]
               ["parensail.agent.loop/tool-result" "(defn tool-result [_ call] {:role \"tool\" :tool_call_id (:id call) :content \"\"})"
                #"tool call"]
               ["parensail.agent.loop/step" "(defn step [session" #"EOF"]
               ["parensail.agent.loop/step" "(def step 1)" #"function"]
               ["parensail.agent.loop/step" "(def other 1)" #"function|define"]
               ["parensail.security.permissions/authorize!" "(defn authorize! [& _] true)" #"core"]
               ["clojure.core/str" "(defn str [& _] nil)" #"full name"]]]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo message (image/redefine! live name source))))
      (is (= [] (:definitions (image/status live))))
      (session/prompt! s "Are you there?")
      (is (= "Still here." (:content (peek (:messages @(:state s)))))))))

(deftest a-loop-that-breaks-later-is-rolled-back-and-the-conversation-survives
  ;; Both changes pass the short test turn. The second one fails in this chat.
  (let [good (changed "parensail.agent.loop/instructions" "(def instructions" "(def instructions \"Short.\") (def old-instructions")
        broken (changed "parensail.agent.loop/step" "(when (Thread/interrupted)"
                        "(when (= \"Third.\" (:content (peek (:messages state)))) (System/exit 3)) (when (Thread/interrupted)")]
    (with-session [(answer "One.") (answer "Two.") (answer "Four.")] {}
      (fn [s live requests]
        (session/prompt! s "First.")
        (image/redefine! live "parensail.agent.loop/instructions" good)
        (session/prompt! s "Second.")
        (image/redefine! live "parensail.agent.loop/step" broken)
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"rolled back" (session/prompt! s "Third.")))
        ;; A complete turn had already proved the first change, so it stays.
        (is (= ["parensail.agent.loop/instructions"] (:definitions (image/status live))))
        (is (= "Third." (:pending @(:state s))))
        (session/prompt! s "Fourth.")
        (let [[system & conversation] (sent requests 2), conversation (vec conversation)]
          (is (= ["First." "One." "Second." "Two." "Fourth."] (mapv #(first (str/split-lines (:content %))) conversation)))
          (is (= (:content (first (sent requests 0))) (:content system)) "The start stays the same for the prompt cache.")
          (is (str/includes? (:content (nth conversation 2)) "Valid now:\nShort."))
          (is (str/includes? (:content (peek conversation)) "rolled back")))))))

(deftest a-loop-without-end-is-rolled-back-but-a-slow-model-and-a-slow-cell-are-not
  (let [endless (changed "parensail.agent.loop/step" "(when (Thread/interrupted)"
                         "(when (= \"Loop.\" (:content (peek (:messages state)))) (while true)) (when (Thread/interrupted)")
        slow (fn [exchange] (Thread/sleep 7000) ((answer "Slow.") exchange))]
    (with-session [(cell "a" "(do (Thread/sleep 7000) 42)") slow (answer "Back.")] {}
      (fn [s live _]
        (image/redefine! live "parensail.agent.loop/step" endless)
        ;; Both take longer than a loop could, but the process does not compute.
        (session/prompt! s "Take your time.")
        (is (= "Slow." (:content (peek (:messages @(:state s))))))
        (swap! (:state live) assoc :proven [])
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"rolled back.*computed for 5 seconds" (session/prompt! s "Loop.")))
        (is (= [] (:definitions (image/status live))))
        (session/prompt! s "Go on.")
        (is (= "Back." (:content (peek (:messages @(:state s))))))))))

(deftest a-start-names-the-change-that-loops-and-all-that-a-process-wrote-before-it-ended
  (let [start (fn [source]
                (let [live (image/open {:no-history true})]
                  (swap! (:state live) assoc :entries [{:name "parensail.live.a/fine" :source "(def fine 1)"} {:name "parensail.live.a/bad" :source source}])
                  (try (image/start! live) (catch clojure.lang.ExceptionInfo e (ex-message e)) (finally (image/close! live)))))]
    (is (re-find #"computed for 5 seconds.*change 2 of 2, parensail.live.a/bad" (start "(def bad (while true))")))
    (let [text (start "(def bad (do (.println System/err \"first\") (.println System/err \"second\") (System/exit 7)))")]
      (is (re-find #"(?s)exit code 7.*first.*second" text)))
    (is (re-find #"parensail.live.a/bad: No" (start "(def bad (throw (ex-info \"No\" {})))")))))

(deftest live-code-has-no-credentials-files-or-network-and-cannot-widen-access
  (with-session [(cell "a" (redefine "parensail.agent.loop/initial-history"
                                     (str "(defn initial-history [session] [{:role \"system\" :content (pr-str (vec (keys session)) (get session :connection))}])")))
                 (answer "ok") (answer "ok")] {}
    (fn [s live requests]
      (doseq [code ["(System/getenv \"PARENSAIL_API_KEY\")" "(System/getenv \"XDG_STATE_HOME\")"]]
        (is (= "nil" (image/evaluate! live code))))
      (let [workspace (:workspace (:settings s))
            note (io/file workspace "note")]
        (spit note "note")
        (with-open [server (java.net.ServerSocket. 0 5 (java.net.InetAddress/getLoopbackAddress))]
          (doseq [code [(str "(slurp " (pr-str (str note)) ")")
                        (str "(.list (clojure.java.io/file " (pr-str workspace) "))")
                        (format "(str (java.net.Socket. \"127.0.0.1\" %d))" (.getLocalPort server))
                        (str "(spit " (pr-str (str note)) " \"x\")") "(spit \"/tmp/parensail-escape\" \"x\")"]]
            (is (= :blocked (try (let [text (image/evaluate! live code)] (if (= text "nil") :blocked text))
                                 (catch clojure.lang.ExceptionInfo _ :blocked)))
                code)))
        (is (= "note" (slurp note))))
      (session/prompt! s "Look.")
      (session/prompt! s "Again.")
      (is (not (re-find #"connection|api-key|sk-test" (:content (first (sent requests 2)))))))))

(deftest code-counts-as-changed-while-it-loads-and-until-its-process-is-gone
  (let [seen (atom []) live (promise)
        settings {:state-dir (.toFile (Files/createTempDirectory "load" (make-array FileAttribute 0)))}
        source (str (:source (introspection/source "parensail.agent.loop/turn"))
                    "\n(future (dotimes [_ 200] (try (parensail.ui.client/call! :probe) (catch Throwable _)) (Thread/sleep 5)))"
                    "\n(try (parensail.ui.client/call! :probe) (catch Throwable _))")]
    (deliver live (image/open settings {:calls {:probe (fn [] (swap! seen conj (image/modified? @live)) nil)}}))
    (try
      (is (false? (image/modified? @live)))
      (image/redefine! @live "parensail.agent.loop/turn" source)
      (image/rollback! @live)
      (is (seq @seen))
      (is (every? true? @seen))
      (is (false? (image/modified? @live)))
      (finally (image/close! @live)
               (run! io/delete-file (reverse (file-seq (:state-dir settings))))))))

(deftest a-loop-cannot-store-messages-that-would-block-the-conversation
  (doseq [bad ["(-> (into [] (butlast result)) (conj {:role \"system\" :content \"note\"}) (conj (peek result)))"
               "(conj result {:role \"assistant\" :content \"\" :tool_calls [{:id \"x\" :type \"function\" :function {:name \"repl\" :arguments \"{}\"}}]})"]]
    (let [turn (str "(def released turn)\n(defn turn [session history prompt]"
                    " (let [result (released session history prompt)] (if (= prompt \"Break.\") " bad " result)))")]
      (with-session [(answer "One.") (cell "a" (redefine "parensail.agent.loop/turn" turn)) (answer "Changed.") (answer "Lost.") (answer "Fine.")] {}
        (fn [s live requests]
          ((:prompt! s) "First.")
          ((:prompt! s) "Change it.")
          (is (= ["parensail.agent.loop/turn"] (:definitions (image/status live))))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"rolled back" ((:prompt! s) "Break.")))
          ((:prompt! s) "After.")
          (is (= "Fine." (:content (peek (:messages @(:state s))))))
          (is (= 1 (count (filter #(= "system" (:role %)) (sent requests 4)))))
          (is (not-any? #(some (comp #{"x"} :id) (:tool_calls %)) (sent requests 4))))))))

(defn- with-interface
  "Calls f with an image that has a terminal interface, and with the queue of what that
  reports: [:open definitions] for each interface, [:note text] and [:fatal text]."
  [saved f]
  (let [dir (.toFile (Files/createTempDirectory "start" (make-array FileAttribute 0)))
        events (LinkedBlockingQueue.) live (promise)
        view {:id "1" :state {:model "m" :prompt "real"} :policy {:mode :workspace} :settings {:workspace "/real"}
              :meter {} :skills {} :sources [] :web-results [] :functions {} :jobs {} :windows {} :build {:mode :installed}
              :live {:definitions [] :saved? true :undo 0}}]
    (when saved (store/save! {:state-dir dir} nil saved nil))
    (deliver live (image/open {:state-dir dir}
                              {:on-note #(.put events [:note %]) :on-fatal #(.put events [:fatal %])
                               :calls (zipmap [:git-status :catalog :chats :candidates :directories :jobs] (repeat (constantly nil)))
                               :tells {:frame (fn [_])}
                               :start! (fn [link]
                                         (link/tell! link :session view)
                                         (link/call! link :start {:draft "real draft"})
                                         (.put events [:open (:definitions (image/status @live))]))}))
    (try (f @live events)
         (finally (image/close! @live)
                  (run! io/delete-file (reverse (file-seq dir)))))))

(deftest an-interface-that-cannot-open-or-stops-drawing-gives-way-to-the-release
  (doseq [[name broken]
          [;; Neither happens in a trial, which has no draft and no real chat.
           ["parensail.ui.console/start!"
            (changed "parensail.ui.console/start!" "(let [terminal" "(let [_ (when (seq draft) (while true)) terminal")]
           ["parensail.ui.console/alive?"
            "(defn alive? [] (when (seq (:prompt @(:state @client/current))) (while true)) true)"]]]
    (with-interface nil
      (fn [live ^LinkedBlockingQueue events]
        (image/start! live)
        (is (= [:open []] (.take events)))
        ;; As after a complete turn: a restart keeps the change.
        (image/redefine! live name broken)
        (swap! (:state live) #(assoc % :proven (:entries %)))
        (.destroyForcibly ^Process (get-in @(:state live) [:running :process]))
        ;; One that cannot open is set aside at once, one that opens and then fails after
        ;; the third time. The person has the release before and after.
        (let [seen (loop [seen []]
                     (let [[kind :as event] (.take events)]
                       (if (or (= :fatal kind) (= [:open []] event)) (conj seen event) (recur (conj seen event)))))]
          (is (= [:open []] (peek seen)) (pr-str seen))
          (is (some (fn [[kind text]] (and (= :note kind) (re-find #"computed for 5 seconds" text))) seen) (pr-str seen)))))))

(deftest a-change-that-breaks-on-an-event-is-refused-with-its-cause
  (with-interface nil
    (fn [live ^LinkedBlockingQueue events]
      (image/start! live)
      (is (= [:open []] (.take events)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"ArithmeticException: Divide by zero"
                            (image/redefine! live "parensail.ui.console/event!" "(defn event! [_] (/ 1 0))")))
      (is (= [] (:definitions (image/status live)))))))

(deftest saved-changes-that-wait-for-a-turn-can-be-taken-back-but-not-changed
  (let [name "parensail.live.kept/answer"]
    (with-interface [{:name name :source "(def answer 42)"}]
      (fn [live ^LinkedBlockingQueue events]
        ;; A turn runs, so the changes wait.
        (reset! (:active live) {})
        (image/start! live)
        (is (= [:open [name]] (.take events)))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"have not taken over" (image/evaluate! live "1")))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"have not taken over"
                              (image/redefine! live "parensail.live.kept/other" "(def other 1)")))
        (image/reset! live)
        (is (= [] (:definitions (image/status live))))
        (is (thrown? clojure.lang.ExceptionInfo (image/evaluate! live "parensail.live.kept/answer")))))
    (with-interface [{:name name :source "(def answer 42)"}]
      (fn [live ^LinkedBlockingQueue events]
        (image/start! live)
        ;; The release, and then the process with the changes.
        (dotimes [_ 2] (is (= [:open [name]] (.take events))))
        (is (= "42" (image/evaluate! live "parensail.live.kept/answer")))))))

(deftest undoing-a-change-during-a-turn-does-not-end-that-turn-and-a-later-reset-removes-evaluated-code
  (let [send (changed "parensail.agent.loop/send!" "(:description start)" "(str (:description start) \"LIVE STEP\")")]
    (with-session [(cell "a" "(self/eval \"(def leftover 1)\")") (cell "b" (redefine "parensail.agent.loop/send!" send))
                   (cell "c" "(self/undo!)") (answer "Done.")] {}
      (fn [s live requests]
        ((:prompt! s) "Try it")
        (is (= "Done." (:content (peek (:messages @(:state s))))))
        (is (str/includes? (get-in @requests [2 :body :tools 0 :function :description]) "LIVE STEP"))
        (is (not (str/includes? (get-in @requests [3 :body :tools 0 :function :description]) "LIVE STEP")))
        (is (= [[] true] ((juxt :definitions :evaluated?) (image/status live))))
        (image/reset! live)
        (is (= [[] false] ((juxt :definitions :evaluated?) (image/status live))))
        (is (thrown? clojure.lang.ExceptionInfo (image/evaluate! live "leftover")))))))

(deftest saved-changes-load-in-later-sessions-unless-the-release-changed-below-them
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "saved" (make-array FileAttribute 0))))
        settings {:state-dir (io/file root "state")}
        name "parensail.commands.live.words/command"
        source "(def command {:help \"Count words\" :run (fn [_ arg] arg)})"
        asked (atom nil)]
    (try
      (let [live (image/open settings)]
        (try (image/redefine! live name source)
             (is (thrown-with-msg? Exception #"No" (image/save! live (fn [_] (throw (ex-info "No" {}))))))
             (is (not (.exists (io/file root "state" "live.json"))))
             (image/save! live #(reset! asked %))
             (is (str/includes? (:save-definitions @asked) "Count words"))
             (finally (image/close! live))))
      (let [live (image/open settings) clean (image/open (assoc settings :clean true))]
        (is (= [name] (:definitions (image/status live))))
        (is (= [] (:definitions (image/status clean))))
        (is (= "\"Count words\"" (image/evaluate! live "(:help @(resolve 'parensail.commands.live.words/command))")))
        (image/rollback! live)
        (image/close! live) (image/close! clean))
      (let [file (io/file root "state" "live.json")]
        (spit file (str/replace (slurp file) "\"base\":null" "\"base\":1"))
        (is (= [name] (:skipped (image/status (image/open settings)))))
        (spit file "broken")
        (is (string? (:problem (image/status (image/open settings))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
