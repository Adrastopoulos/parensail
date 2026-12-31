(ns parensail.session.core-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.commands.session.status :as status]
            [parensail.security.permissions :as permissions]
            [parensail.provider :as provider]
            [parensail.repl.host :as repl]
            [parensail.agent.jobs :as jobs]
            [support.http :as http]
            [support.turns :as turns]
            [parensail.session.core :as session]
            [parensail.ui.terminal :as term]
            [parensail.workspace.git :as git])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration]))

(defn- cell [id code]
  {:index 0 :id id :function {:name "repl" :arguments (str (json/write-str {:code code}) "\n")}})

(defn- calls [& code]
  (http/sse {:choices [{:delta {:tool_calls code} :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- notes? [request]
  (str/starts-with? (str (:content (peek (get-in request [:body :messages])))) "This request comes from Parensail"))

(defn- scripted
  "Gives the replies in order to the requests of the work. The model list and the
  notes for a long chat are asked for beside it, at any time."
  [replies listed]
  (let [replies (atom replies)]
    (repeat (fn [exchange]
              (let [request http/*request*]
                ((cond (nil? (:body request)) (or listed (http/respond 200 {} "{\"data\":[]}"))
                       (notes? request) (answer "Notes.")
                       :else (ffirst (swap-vals! replies rest)))
                 exchange))))))

(defn- last-work [requests] (last (filter :body (remove notes? requests))))

(deftest a-repl-that-starts-while-its-chat-closes-ends-with-the-chat
  (let [workspace (.toFile (Files/createTempDirectory "closing" (make-array FileAttribute 0)))
        start repl/start]
    (try
      (doseq [[begin! outcome] [[#(session/evaluate! % "(spit \"ran\" \"x\")") InterruptedException]
                                ;; The REPL that starts before the first cell needs it.
                                [session/warm! nil]]]
        (let [starting (promise) closed (promise) started (promise)]
          (with-redefs [repl/start (fn [& args]
                                     (deliver starting true)
                                     ;; Neither the start nor the end of a chat can hurry the other.
                                     (try @closed (catch InterruptedException _ @closed))
                                     (let [worker (apply start args)] (deliver started worker) worker))]
            (let [s (session/open-session {:workspace workspace :interactive? true :event! identity :approve (constantly true)})
                  work (future (try (begin! s) nil (catch Throwable e (class e))))
                  _ @starting
                  closing (future ((:close! s)))]
              (while (not (jobs/closed? (:background s))) (Thread/sleep 5))
              (when outcome @closing)
              (deliver closed true)
              @closing
              (is (= outcome @work))
              (is (.waitFor ^Process (:process @started) 30 java.util.concurrent.TimeUnit/SECONDS))
              (is (nil? @(:worker s)))))))
      (is (empty? (.list workspace)) "the cell of a closed chat does not run")
      (finally (run! io/delete-file (reverse (file-seq workspace)))))))

(deftest a-resumed-chat-hears-once-that-its-definitions-are-gone
  (let [root (.toFile (Files/createTempDirectory "fresh" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)]
    (try
      (http/with-provider :openai-chat [(calls (cell "a" "(def x 1)")) (answer "One.") (answer "Two.") (answer "Three.") (answer "Four.")]
        (fn [connection requests]
          (let [open #(session/open-session {:connection connection :workspace workspace :model "m" :save? true :resume %
                                             :state-dir (io/file root "state") :interactive? true :event! identity})
                ask! (fn [id text] (let [s (open id)] (try (session/prompt! s text) (:id s) (finally ((:close! s))))))
                id (ask! nil "Define x")]
            (run! #(ask! id %) ["Second" "Third" "Fourth"])
            (is (= [false true false false]
                   (mapv #(str/includes? (:content (peek (get-in % [:body :messages]))) "Fresh REPL") (rest @requests)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest temporary-files-outlive-a-repl-that-dies-and-go-with-the-chat
  (let [workspace (.toFile (Files/createTempDirectory "temporary" (make-array FileAttribute 0)))
        s (session/open-session {:workspace workspace :interactive? true :event! identity})
        cell #(try (repl/text (session/evaluate! s %)) (catch Exception e (ex-message e)))
        dir (edn/read-string (cell "(System/getenv \"TMPDIR\")"))]
    (try
      (cell "(spit (str (System/getenv \"TMPDIR\") \"/note\") \"kept\")")
      (cell "(System/exit 1)")
      (is (= "\"kept\"" (cell "(slurp (str (System/getenv \"TMPDIR\") \"/note\"))")))
      (finally ((:close! s)) (.delete workspace)))
    (is (not (.exists (io/file dir))))))

(deftest a-stop-while-the-repl-starts-does-not-break-the-next-cells
  (let [open git/open begun (promise)]
    (with-redefs [git/open (fn [workspace] (deliver begun true) (Thread/sleep 1000) (open workspace))]
      (http/with-provider :openai-chat [(calls (cell "a" "1")) (calls (cell "b" "(+ 40 2)")) (answer "Done")]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace "." :model "m" :interactive? true :event! identity})]
            (try
              (let [ended (promise)
                    turn (Thread/startVirtualThread #(deliver ended (try (session/prompt! s "First") (catch InterruptedException _ :stopped))))]
                (is (true? (deref begun 10000 false)))
                (.interrupt turn)
                (is (= :stopped (deref ended 10000 nil))))
              (session/prompt! s "Second")
              (is (= "42" (:content (peek (get-in @requests [2 :body :messages])))))
              (finally ((:close! s))))))))))

(deftest the-agent-names-the-chat-from-the-repl
  (http/with-provider :openai-chat
    [(calls (cell "a" "(session/name \"Fix  invoice\nrounding\")")) (answer "Done")]
    (fn [connection _]
      (let [s (session/open-session {:connection connection :workspace "." :model "model-a"
                                     :interactive? true :event! identity})]
        (try
          (session/prompt! s "hello")
          (is (= "Fix invoice rounding" (:name @(:state s))))
          (finally ((:close! s))))))))

(deftest what-a-chat-does-shows-until-the-person-has-seen-how-a-turn-ended
  (let [asked (promise)]
    (http/with-provider :openai-chat
      [(answer "It is 42.") (http/respond 401 {} "") (fn [_] (deliver asked true) (Thread/sleep 20000)) (answer "Started.")]
      (fn [connection _]
        (let [s (session/open-session {:connection connection :workspace "." :model "m" :interactive? true :background? true :event! identity})
              shown (atom [])
              ;; What a terminal gets: each change, once.
              changes! (fn [f]
                         (reset! shown [])
                         (f)
                         (mapv first (partition-by identity (mapv :state @shown))))]
          (add-watch (:state s) ::shown (fn [& _] (swap! shown conj (session/standing s))))
          (try
            (is (= {:state "idle"} (session/standing s)))
            (is (= ["working" "done"] (changes! #(session/prompt! s "What is it?"))))
            (is (= {:state "done" :text "It is 42."} (session/standing s)))
            (session/seen! s)
            (is (= {:state "idle"} (session/standing s)))
            (is (= ["working" "error"] (changes! #(try (session/prompt! s "Again") (catch Exception _)))))
            (is (not (str/blank? (:text (session/standing s)))))
            (testing "who stops a turn knows that"
              (is (= ["working" "idle"]
                     (changes! #(let [turn (Thread/startVirtualThread (fn [] (try (session/prompt! s "Wait") (catch Throwable _))))]
                                  (is (true? (deref asked 10000 false)))
                                  (.interrupt turn)
                                  (.join turn 10000))))))
            (testing "a job goes on after the turn, and its end starts another one"
              (jobs/add! (:background s) {:id "build" :kind :command :label "build" :state :running})
              (session/prompt! s "Start it")
              (is (= {:state "working"} (session/standing s))))
            (finally ((:close! s)))))))))

(defn- listing [& models]
  (http/respond 200 {} (json/write-str {:data models})))

(deftest large-reads-stay-available-unless-the-model-window-requires-a-cut
  (doseq [[opts listed expected] [[{} {:id "m"} ["a" "b" "c"]]
                                  [{} {:id "m" :context_window 20000} ["c"]]
                                  [{} {:id "m" :context_window 1000000} ["a" "b" "c"]]
                                  [{:context-windows {"m" 20000}} nil ["c"]]
                                  [{:model-window (constantly 18000)} nil ["c"]]]
          :let [reads (mapv #(calls (cell % "(.repeat \"x\" 14000)")) ["a" "b" "c"])]]
    (http/with-provider :openai-chat (scripted (conj reads (answer "done")) (when listed (listing listed)))
      (fn [connection requests]
        (let [s (session/open-session (merge {:connection connection :workspace "." :model "m"
                                              :interactive? true :event! identity} opts))]
          (try
            (session/prompt! s "Compare all three documents")
            (let [messages (get-in (last-work @requests) [:body :messages])]
              (is (= expected (vec (keep :tool_call_id messages))))
              (is (= (if listed 1 0) (count (remove :body @requests))) "The window is asked for once, and not if a setting tells it.")
              (is (= ["a" "b" "c"] (vec (keep :tool_call_id (:messages @(:state s)))))))
            (finally ((:close! s)))))))))

(deftest a-chat-says-once-that-nobody-tells-the-window-and-learns-it-from-a-refusal
  (let [root (.toFile (Files/createTempDirectory "window" (make-array FileAttribute 0)))
        notices (atom [])
        too-long (http/respond 400 {} (json/write-str {:error {:code "context_length_exceeded" :message "Too long."}}))
        read-much #(calls (cell % "(.repeat \"x\" 14000)"))]
    (try
      (http/with-provider :openai-chat
        (scripted [(read-much "a") (read-much "b") (read-much "c") too-long (answer "One") (read-much "d") (read-much "e") (answer "Two")]
                  (listing {:id "m"}))
        (fn [connection requests]
          (let [settings {:connection connection :workspace (doto (io/file root "work") .mkdir) :model "m" :interactive? true
                          :save? true :state-dir (io/file root "state")
                          :event! #(when (= :notice (:type %)) (swap! notices conj (:text %)))}
                sizes #(map (fn [request] (transduce (map (comp count :content)) + (get-in request [:body :messages])))
                            (filter :body (remove notes? @requests)))
                first-session (session/open-session settings)]
            (try (session/prompt! first-session "Read three")
                 (finally ((:close! first-session))))
            (let [refused (nth (sizes) 3)
                  next-session (session/open-session (assoc settings :resume (:id first-session)))]
              (is (< 42000 refused) "Without a window the chat is not cut early.")
              (try (session/prompt! next-session "Read two more")
                   (finally ((:close! next-session))))
              (is (every? #(< % refused) (drop 4 (sizes))) "No later request is as long as the refused one.")
              (is (= 1 (count (filter #(str/includes? % ":context-windows {\"m\" TOKENS}") @notices))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest the-token-count-of-a-reply-decides-how-much-text-the-window-takes
  (doseq [[chars-per-token expected] [[4 ["a" "b" "c"]] [1 ["c"]]]]
    (let [read-one (fn [id]
                     (fn [exchange]
                       (let [chars (transduce (map (comp count :content)) + (get-in http/*request* [:body :messages]))]
                         ((http/sse {:choices [{:delta {:tool_calls [(cell id "(.repeat \"x\" 14000)")]} :finish_reason "tool_calls"}]}
                                    {:choices [] :usage {:prompt_tokens (quot chars chars-per-token)}} "[DONE]")
                          exchange))))]
      (http/with-provider :openai-chat (scripted (conj (mapv read-one ["a" "b" "c"]) (answer "done")) nil)
        (fn [connection requests]
          (let [notices (atom [])
                s (session/open-session {:connection connection :workspace "." :model "m" :context-windows {"m" 20000}
                                         :interactive? true :event! #(when (= :notice (:type %)) (swap! notices conj %))})]
            (try
              (session/prompt! s "Compare all three documents")
              (is (empty? @notices) "The chat makes room without interrupting the person.")
              (is (= expected (vec (keep :tool_call_id (get-in (last-work @requests) [:body :messages])))))
              (finally ((:close! s))))))))))

(deftest a-fresh-worker-can-recover-evicted-evidence-without-repeating-a-write
  (let [root (.toFile (Files/createTempDirectory "recall" (make-array FileAttribute 0)))
        workspace (doto (io/file root "project") .mkdir)
        settings {:workspace workspace :model "m" :interactive? true :save? true
                  :state-dir (io/file root "sessions") :event! identity :context-windows {"m" 6000}}]
    (try
      (http/with-provider :openai-chat
        (scripted
         [(calls (cell "a" "(do (spit \"counter\" \"1\" :append true) (print \"trace T92\"))"))
          (calls (cell "b" "(.repeat \"x\" 10000)"))
          (answer "Found a trace.")
          (calls (cell "c" "(-> (session/recall \"trace\" {:before 4 :role \"tool\"}) first :index session/recall :content)"))
          (answer "T92")] nil)
        (fn [connection requests]
          (let [opts (assoc settings :connection connection)
                first-session (session/open-session opts)]
            (try (session/prompt! first-session "Trace the write")
                 (finally ((:close! first-session))))
            (let [next-session (session/open-session (assoc opts :resume (:id first-session)))]
              (try
                (session/prompt! next-session "Which identifier?")
                (let [work (vec (filter :body (remove notes? @requests)))]
                  (is (not (str/includes? (pr-str (get-in work [3 :body :messages])) "T92")))
                  (is (str/includes? (:content (peek (get-in work [4 :body :messages]))) "trace T92")))
                (is (= "1" (slurp (io/file workspace "counter"))))
                (finally ((:close! next-session))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest an-interactive-persistent-task-keeps-working-after-an-ungranted-host-operation
  (let [root (.toFile (Files/createTempDirectory "unattended" (make-array FileAttribute 0)))
        file (io/file root "result")
        blocked (io/file root "blocked")]
    (try
      (http/with-provider :openai-chat
        [(calls (cell "a" "(project/run \"sh\" \"-c\" \"printf hello > result\")"))
         (calls (cell "b" "(host/run \"touch\" \"blocked\")"))
         (calls (cell "c" "(:out (project/run \"cat\" \"result\"))"))
         (answer "done")]
        (fn [connection requests]
          (let [s (session/open-session {:connection connection :workspace root :model "model-a"
                                         :commands true :interactive? true :event! identity
                                         :approve (fn [_] (throw (AssertionError. "Unexpected prompt")))})]
            (try
              (session/prompt! s "work" (java.time.Duration/ofSeconds 30))
              (is (= "hello" (slurp file)))
              (is (not (.exists blocked)))
              (let [[_ refusal result] (filter :tool_call_id (get-in (last @requests) [:body :messages]))]
                (is (str/includes? (:content refusal) "unattended"))
                (is (= "\"hello\"" (:content result))))
              (finally ((:close! s)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest branching-a-live-or-closed-session-preserves-history-but-never-inherits-authority
  (let [root (.toFile (Files/createTempDirectory "branch" (make-array FileAttribute 0)))
        workspace (doto (io/file root "work") .mkdir)
        other (doto (io/file root "other") .mkdir)
        settings {:workspace workspace :state-dir (io/file root "state") :model "m" :save? true
                  :interactive? true :event! identity :commands true :approve (constantly :session)}]
    (try
      (http/with-provider :openai-chat
        [(http/sse {:choices [{:delta {:content "Parent" :reasoning_content "not-for-a-fork"}
                               :finish_reason "stop"}]} "[DONE]")
         (answer "Child") (answer "Original")]
        (fn [connection requests]
          (let [opts (assoc settings :connection connection)
                parent (session/open-session opts)
                id (:id parent)
                branch (assoc opts :fork id :approve (constantly false))]
            (try
              (session/prompt! parent "Initial question")
              (session/evaluate! parent "(def parent-only 1) (host/run \"/bin/pwd\")")
              (let [source ((:fork-snapshot parent))
                    child (session/open-session (assoc branch :source source))]
                (try
                  (is (not= id (:id child)))
                  (is (= 1 (count @requests)))
                  (is (nil? (:requests @(:meter child))))
                  (is (= "nil" (session/evaluate! child "(resolve 'parent-only)")))
                  (is (thrown-with-msg? Exception #"declined" (session/evaluate! child "(host/run \"/bin/pwd\")")))
                  (is (thrown? clojure.lang.ExceptionInfo (session/open-session (assoc branch :source source :workspace other))))
                  (session/prompt! child "Alternative")
                  (session/prompt! parent "Keep going")
                  (is (= ["Initial question" "Parent" "Alternative"]
                         (mapv #(first (str/split-lines (:content %))) (rest (get-in @requests [1 :body :messages])))))
                  (is (not (str/includes? (pr-str (get-in @requests [1 :body])) "not-for-a-fork")))
                  (is (= ["Initial question" "Parent" "Keep going"]
                         (mapv :content (rest (get-in @requests [2 :body :messages])))))
                  (finally ((:close! child)))))
              (finally ((:close! parent))))
            (let [other-fork (session/open-session branch)]
              (try
                (is (= ["Initial question" "Parent" "Keep going" "Original"]
                       (mapv :content (:messages other-fork))))
                (finally ((:close! other-fork))))
              (let [resumed (session/open-session (assoc opts :resume (:id other-fork)))]
                (try (is (= (:messages other-fork) (:messages resumed)))
                     (is (= 3 (count @requests)))
                     (finally ((:close! resumed)))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-workspace [f]
  (let [root (.toFile (Files/createTempDirectory "facts" (make-array FileAttribute 0)))]
    (try (f (doto (io/file root "work") .mkdir) (io/file root "state"))
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest a-time-limit-turns-on-persistent-reasoning-only-for-a-model-that-has-it
  (let [catalog (http/respond 200 {} (json/write-str {:models [{:slug "deep" :supported_reasoning_levels [{:effort "high"} {:effort "persistent"}]}
                                                               {:slug "plain" :supported_reasoning_levels [{:effort "high"}]}]}))]
    (http/with-provider :openai-chat
      [catalog (apply http/sse (turns/tool-turn :openai-responses)) (apply http/sse (turns/text-turn :openai-responses))
       (apply http/sse (turns/text-turn :openai-responses)) catalog (apply http/sse (turns/text-turn :openai-responses))]
      (fn [{:keys [base-url]} requests]
        (let [connection (provider/connect {:protocol :openai-chat :base-url base-url :list "/models?client_version="
                                            :routes [{:models "*" :protocol :openai-responses :base-url (str base-url "/alternate")}]})
              s (session/open-session {:connection connection :workspace "." :model "deep" :effort "high"
                                       :interactive? true :event! identity})
              limit (Duration/ofMinutes 90)]
          (try
            (session/prompt! s "Migrate it" limit)
            (session/prompt! s "And now?")
            (session/set-model! s "plain")
            (session/prompt! s "Migrate this too" limit)
            (let [[_ start continued attended _ plain] @requests]
              (doseq [{:keys [target body]} [start continued]]
                (is (= "POST /v1/alternate/responses" target))
                (is (= {:experimental {:persistent {:deadline "24h"}}} (:reasoning body)))
                (is (= ["function" "clock"] (map :type (:tools body))))
                ;; Anywhere before the prompt, the model plans for the 24 hours of the API instead.
                (let [[_ [prompt deadline]] (split-with #(not= "user" (:role %)) (:input body))]
                  (is (str/includes? (pr-str prompt) "time limit is 1h30m"))
                  (is (= "developer" (:role deadline)))
                  (is (re-find #"^The task deadline is \d{4}-\d\d-\d\d \d\d:\d\d:\d\d UTC\. This replaces" (:content deadline)))))
              (is (some #(= "sealed" (:encrypted_content %)) (get-in continued [:body :input])))
              (doseq [{:keys [target body]} [attended plain]]
                (is (= "POST /v1/alternate/responses" target))
                (is (= {:effort "high"} (:reasoning body))))
              (is (str/includes? (pr-str (peek (get-in plain [:body :input]))) "time limit is 1h30m"))
              (is (not (str/includes? (pr-str (peek (get-in attended [:body :input]))) "time limit"))))
            (finally ((:close! s)))))))))

(deftest stopping-a-form-ends-its-commands-and-keeps-every-definition
  (with-workspace
    (fn [workspace _]
      (let [notices (atom [])
            s (session/open-session {:workspace workspace :interactive? true
                                     :event! #(when (= :notice (:type %)) (swap! notices conj (:text %)))})
            started (io/file workspace "started")
            ;; Nothing but the stop ends this shell and its child. A sandbox can give
            ;; processes other numbers, so their command line names them.
            pause (str "sleep " (+ 100000 (rand-int 900000)))
            command (str pause " & touch started; wait; touch survived")
            alive (fn [] (with-open [processes (java.lang.ProcessHandle/allProcesses)]
                           (into [] (comp (map #(.orElse (.commandLine (.info ^java.lang.ProcessHandle %)) "")) (filter #(str/includes? % pause)))
                                 (iterator-seq (.iterator processes)))))
            stop-during (fn [lane code]
                          (.delete started)
                          (let [outcome (promise)
                                thread (Thread/startVirtualThread
                                        #(deliver outcome (binding [session/*lane* lane]
                                                            (try (session/evaluate! s code) (catch InterruptedException _ :stopped)))))]
                            (loop [tries 500]
                              (when-not (or (.exists started) (zero? tries)) (Thread/sleep 20) (recur (dec tries))))
                            (.interrupt thread)
                            (deref outcome 60000 :timeout)))]
        (try
          (session/evaluate! s "(defn price [c] (* 2 c))")
          (doseq [code [(str "(do (sh " (pr-str command) ") (spit \"next\" \"\"))")
                        (str "(doall (pmap (fn [_] (sh " (pr-str command) ") (spit \"next\" \"\")) (range 3)))")
                        "(do (spit \"started\" \"\") (Thread/sleep 60000))"
                        ;; This form ignores its interrupt and then waits for the host.
                        "(do (spit \"started\" \"\") (try (Thread/sleep 60000) (catch Throwable _)) (session/info))"]]
            (is (= :stopped (stop-during "agent" code)) code)
            (is (= "42" (session/evaluate! s "(price 21)")) code))
          (is (= [] (alive)))
          (let [agent-form (future (session/evaluate! s "(do (Thread/sleep 1500) :agent)"))]
            (is (= :stopped (stop-during "person" "(do (spit \"started\" \"\") (Thread/sleep 60000))")))
            (is (= ":agent" (deref agent-form 10000 :timeout))))
          (is (= [] (filterv #(.exists (io/file workspace %)) ["survived" "next"])))
          (is (empty? @notices))
          ;; Nothing in a JVM can interrupt this loop. Only the person ends the REPL for it.
          (is (= :stopped (stop-during "agent" "(do (spit \"started\" \"\") (loop [] (recur)))")))
          (is (= 1 (count @notices)))
          (is (= "42" (session/evaluate! s "(price 21)")))
          (is (thrown-with-msg? Exception #"process ended" (session/evaluate! s "(System/exit 0)")))
          (is (= "nil" (session/evaluate! s "(resolve 'price)")))
          (finally ((:close! s))))))))

(deftest one-cell-describes-the-app-and-the-live-session-without-the-host-path-of-the-app
  (with-workspace
    (fn [workspace _]
      (let [s (session/open-session {:workspace workspace :model "m" :effort "low" :interactive? true :event! identity
                                     :commands true :approve (constantly false)
                                     :web {:search {:server :engine :tool "find"}} :mcp {:engine {:command "/unavailable"}}
                                     :allow ["Bash(/bin/pwd)"]})
            cell #(session/evaluate! s "[(runtime/info) (session/info) (runtime/capabilities)]")]
        (try
          (let [[app current able :as facts] (edn/read-string (cell))]
            (is (= ["source" "unknown" false false]
                   (map app [:mode :revision :workspace-source? :reload?])))
            (is (= {:id (:id s) :model "m" :effort "low" :mode "workspace" :saved? false}
                   (select-keys current [:id :model :effort :mode :saved?])))
            (is (= (.getCanonicalPath workspace) (:workspace current)))
            (is (= [{:allow ["Bash(/bin/pwd)"]} 0] (map able [:permission-rules :allowed-now])))
            (is (not (str/includes? (pr-str facts) (System/getProperty "user.dir")))))
          (session/set-model! s "n")
          (session/set-effort! s nil)
          (permissions/change! (:policy s) :auto)
          (permissions/change! (:policy s) :reset)
          (let [[_ current able] (edn/read-string (cell))]
            (is (= ["n" "default" "auto"] (map current [:model :effort :mode])))
            (is (re-find #"(?i)blocked" (:host-actions able))))
          (finally ((:close! s))))))))

(deftest every-listed-function-exists-in-the-worker-and-read-only-sessions-list-no-writers
  (doseq [options [{:commands true :web true :agents true} {:read-only? true}]]
    (let [s (session/open-session (assoc options :workspace "." :event! identity :interactive? true))
          listed (set (keys (session/functions s)))]
      (try
        (is (= "[]" (session/evaluate! s "(vec (remove (comp resolve symbol) (:functions (runtime/capabilities))))")))
        (is (= listed (set (edn/read-string (session/evaluate! s "(:functions (runtime/capabilities))")))))
        (is (= (not (:read-only? options)) (contains? listed "file/edit") (contains? listed "project/run")))
        (is (str/includes? (session/evaluate! s "(session/info :extra)") "Usage: (session/info)"))
        (finally ((:close! s)))))))

(deftest reload-is-offered-only-where-the-terminal-can-resume-this-conversation
  (with-workspace
    (fn [workspace state-dir]
      (http/with-provider :openai-chat [(answer "a") (answer "b") (answer "c")]
        (fn [connection _]
          (let [settings {:connection connection :workspace workspace :state-dir state-dir :model "m"
                          :interactive? true :event! identity}
                property "parensail.restart"
                previous (System/getProperty property)
                reload? (fn [options]
                          (let [s (session/open-session (merge settings options))]
                            (try
                              (let [before (:reload? (session/runtime-info s))]
                                (session/prompt! s "hello")
                                [before (:reload? (session/runtime-info s))])
                              (finally ((:close! s))))))]
            (try
              (System/setProperty property "unused")
              (is (= [false true] (reload? {:save? true})))
              (is (= [false false] (reload? {})))
              (is (= [false false] (reload? {:save? true :prompt "one-shot"})))
              (finally (if previous (System/setProperty property previous) (System/clearProperty property))))))))))

(deftest status-shows-the-session-id-that-resume-accepts
  (with-workspace
    (fn [workspace state-dir]
      (let [settings {:workspace workspace :state-dir state-dir :model "m" :save? true :event! identity}
            s (session/open-session settings)
            shown (atom "")]
        (try
          (with-redefs [term/prose! (fn [_ text] (swap! shown str text "\n"))]
            ((:show status/command) {} ((:run status/command) {:session s :trace (atom "compact")
                                                               :bench {:workspace! (constantly nil)}})))
          (is (str/includes? @shown (:id s)))
          (finally ((:close! s))))))))

(deftest resuming-after-a-stop-at-a-question-never-replays-a-completed-write
  (let [turn (Thread/currentThread)
        root (.toFile (Files/createTempDirectory "resume" (make-array FileAttribute 0)))
        project (io/file root "project")
        file (io/file project "work")
        tool (calls (cell "a" "(spit \"work\" \"done\" :append true)")
                    (assoc (cell "b" "(host/run \"/bin/rm\" \"work\")") :index 1))]
    (.mkdir project)
    (try
      (http/with-provider :openai-chat [tool (answer "recovered") (answer "next")]
        (fn [connection requests]
          (let [settings {:connection connection :workspace project :model "initial-model" :commands true
                          :interactive? true :event! identity :approve (fn [_] (.interrupt ^Thread turn) @(promise))
                          :save? true :state-dir (io/file root "sessions")}
                first-session (session/open-session settings)]
            (try
              (session/set-model! first-session "switched-model")
              (is (thrown? InterruptedException (session/prompt! first-session "write once")))
              (finally ((:close! first-session))))
            (let [next-session (session/open-session (assoc settings :resume :latest))]
              (try
                (is (= 1 (count @requests)))
                (is (:interrupted? @(:state next-session)))
                (session/prompt! next-session "inspect, don't retry")
                (session/set-model! next-session "other-model")
                (session/prompt! next-session "which model?")
                (is (= "done" (slurp file)))
                (let [[_ second third] (map :body @requests)]
                  (is (= ["a" "b"] (vec (keep :tool_call_id (:messages second)))))
                  (is (= "switched-model" (:model second)))
                  (is (str/includes? (get-in second [:messages 0 :content]) "switched-model"))
                  (is (str/includes? (get-in third [:messages 0 :content]) "other-model")))
                (finally ((:close! next-session))))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
