(ns integration.session-images-test
  "Images through a whole session: real worker, real live process, local endpoint."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.attachment :as attachment]
            [support.emulator :refer [await!]]
            [parensail.ui.glass :as glass]
            [parensail.image :as image]
            [parensail.agent.introspection :as introspection]
            [parensail.protocol.a2a.peers :as peers]
            [parensail.protocol.a2a.sdk :as sdk]
            [parensail.protocol.link :as link]
            [parensail.launch :as launch]
            [parensail.options :as options]
            [parensail.script :as script]
            [parensail.session.media :as media]
            [parensail.setup :as setup]
            [support.pictures :refer [base64 huge-png picture]]
            [support.http :as http]
            [parensail.server :as server]
            [parensail.session.core :as session])
  (:import [com.sun.net.httpserver HttpExchange]
           [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- cells [& codes]
  (http/sse {:choices [{:delta {:tool_calls (map-indexed (fn [i code] {:index i :id (str "call" i)
                                                                       :function {:name "repl" :arguments (json/write-str {:code code})}})
                                                         codes)}
                        :finish_reason "tool_calls"}]} "[DONE]"))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(def ^:private red (picture "png" 40 30 0xff0000))
(def ^:private blue (picture "jpeg" 20 10 0x0000ff))
(defn- url [type data] (str "data:" type ";base64," (base64 data)))
(def ^:private red-url (url "image/png" red))
(def ^:private blue-url (url "image/jpeg" blue))

(defn- urls [request]
  (vec (for [{:keys [content]} (get-in request [:body :messages]) :when (vector? content)
             {:keys [type image_url]} content :when (= "image_url" type)]
         (:url image_url))))

(defn- attach! [session data]
  (media/add! (:own (:images session)) (media/prepare data)))

(defn- with-files [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "images" (make-array FileAttribute 0))))
        workspace (doto (io/file root "work") .mkdir)]
    (try (f root {:workspace (str workspace) :state-dir (io/file root "state") :guidance-dir (io/file root "none")
                  :model "m" :context-windows {"m" 1000000}
                  :save? true :interactive? true :event! identity :approve (constantly false)})
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- with-open-session [settings f]
  (let [s (session/open-session settings)]
    (try (f s) (finally ((:close! s))))))

(defn- saved [root pattern]
  (filter #(and (.isFile ^java.io.File %) (re-find pattern (str %))) (file-seq (io/file root "state"))))

(deftest images-are-stored-once-outside-the-journal-and-survive-resume-fork-and-a-new-directory
  (with-files
    (fn [root settings]
      (let [other (doto (io/file root "other") .mkdir)]
        (io/copy blue (io/file (:workspace settings) "blue.txt"))
        (http/with-provider :openai-chat
          [(cells "(file/image \"blue.txt\")" "(+ 1 2)") (answer "A.") (answer "B.") (answer "C.") (answer "D.")]
          (fn [connection requests]
            (let [settings (assoc settings :connection connection)
                  events (atom [])
                  id (with-open-session (assoc settings :event! #(swap! events conj %))
                       (fn [s]
                         (session/prompt! s {:content "[Image 1] and [Image 2]" :images [(attach! s red) (attach! s red)]})
                         (is (= [red-url red-url] (urls (first @requests))))
                         (let [[result sum images] (take-last 3 (get-in (second @requests) [:body :messages]))]
                           (is (= {:role "tool" :tool_call_id "call0" :content "\"[Image attached: JPEG 20×10]\""} result))
                           (is (= "3" (:content sum)))
                           (is (= [{:type "text" :text "Images from tool call call0:"} {:type "image_url" :image_url {:url blue-url}}]
                                  (:content images))))
                         (is (= [["JPEG 20×10"] nil]
                                (map #(some->> (:images %) (mapv attachment/describe)) (filter #(= :result (:type %)) @events))))
                         (is (= [] (filter :bytes (vals @(:own (:images s))))) "Saved images leave memory.")
                         (:id s)))
                  files (saved root #"/images/")]
              (testing "storage"
                (is (= 2 (count files)))
                (is (= #{(seq red) (seq blue)} (set (map #(seq (Files/readAllBytes (.toPath ^java.io.File %))) files))))
                (doseq [[^java.io.File file mode] (cons [(.getParentFile ^java.io.File (first files)) "rwx------"]
                                                        (map #(vector % "rw-------") files))]
                  (is (= mode (PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0))))))
                (let [journal (slurp (first (saved root #"\.jsonl$")))]
                  (is (not (str/includes? journal (subs (base64 red) 0 40))))
                  (is (not (str/includes? journal (subs (base64 blue) 0 40))))))
              (testing "resume, then a move and a fork from there, which has another store"
                (with-open-session (assoc settings :resume id)
                  (fn [s]
                    (session/prompt! s "Again.")
                    (is (= [red-url red-url blue-url] (urls (nth @requests 2))))
                    (let [moved (session/move! s (assoc settings :workspace (str other)))]
                      (try
                        (with-open-session (assoc settings :workspace (str other) :fork id :source ((:fork-snapshot moved)))
                          (fn [child]
                            (session/prompt! child "Fork.")
                            (is (= [red-url red-url blue-url] (urls (nth @requests 3))))
                            (is (= 4 (count (saved root #"/images/"))))))
                        (finally ((:close! moved))))))))
              (testing "a fork of a closed session"
                (with-open-session (assoc settings :fork id)
                  (fn [child]
                    (session/prompt! child "Fork.")
                    (is (= [red-url red-url blue-url] (urls (nth @requests 4))))))))))))))

(deftest a-session-without-history-keeps-images-in-memory-only
  (with-files
    (fn [root settings]
      (http/with-provider :openai-chat [(answer "A.") (answer "B.")]
        (fn [connection requests]
          (with-open-session (assoc settings :connection connection :save? false)
            (fn [s]
              (session/prompt! s {:content "Look." :images [(attach! s red)]})
              (session/prompt! s "Again.")
              (is (= [[red-url] [red-url]] (mapv urls @requests)))
              (is (empty? (saved root #"."))))))))))

(deftest a-prompt-that-failed-keeps-its-images-for-continue
  (with-files
    (fn [_ settings]
      (http/with-provider :openai-chat [(http/respond 400 {} "{\"error\":{\"message\":\"no image input\"}}") (answer "Red.")]
        (fn [connection requests]
          (let [settings (assoc settings :connection connection)
                id (with-open-session settings
                     (fn [s]
                       (is (thrown-with-msg? Exception #"HTTP 400: no image input"
                                             (session/prompt! s {:content "Which color?" :images [(attach! s red)]})))
                       (is (= 1 (count @requests)))
                       (:id s)))]
            (with-open-session (assoc settings :resume id)
              (fn [{:keys [state] :as s}]
                (session/prompt! s {:content (:pending @state) :images (:pending-images @state)})
                (is (= [red-url] (urls (second @requests))))))))))))

(deftest a-worker-can-attach-only-images-of-the-workspace
  (with-files
    (fn [root settings]
      (io/copy red (io/file root "outside.png"))
      (io/copy (huge-png 60000) (io/file (:workspace settings) "bomb.png"))
      (io/copy (picture "png" 1500 1500 :noise) (io/file (:workspace settings) "large.png"))
      (spit (io/file (:workspace settings) "text.png") "text")
      (with-open-session (assoc settings :save? false)
        (fn [s]
          (let [cell #(session/evaluate! s %)]
            (doseq [[path message] [["../outside.png" "relative to this workspace"] [(str (io/file root "outside.png")) "relative to this workspace"]
                                    ["bomb.png" "60000×60000"] ["text.png" "not a PNG"]]]
              (is (str/includes? (cell (str "(file/image " (pr-str path) ")")) message)))
            (testing "a file larger than one message, and the REPL still answers afterwards"
              (is (str/includes? (cell "(file/image \"large.png\")") "1500×1500"))
              (is (= "3" (cell "(+ 1 2)"))))))))))

(deftest live-code-sees-references-only-and-cannot-name-an-image-that-the-core-did-not-give-it
  (with-files
    (fn [_ settings]
      (let [forged {:image (apply str (repeat 64 "a")) :media-type "image/png" :width 4 :height 4}
            live (image/open settings)
            run (:source (introspection/source "parensail.agent.loop/run"))
            ;; Asks for something else only in this conversation, not in the trial.
            with-prompt (fn [prompt]
                          (str run "\n(def released-run run)\n(defn run [session messages prompt]"
                               " (released-run session messages (if (string? prompt) prompt " prompt ")))"))]
        (try
          (http/with-provider :openai-chat [(answer "A.") (answer "B.")]
            (fn [connection requests]
              (with-open-session (assoc settings :connection connection :image live)
                (fn [s]
                  (let [ref (attach! s red)
                        prompt {:content "Look." :images [ref]}]
                    (image/redefine! live "parensail.agent.loop/run" (with-prompt "(assoc prompt :content (pr-str prompt))"))
                    (session/prompt! s prompt)
                    (is (= [(pr-str prompt) red-url]
                           (let [[text image] (:content (last (get-in (first @requests) [:body :messages])))]
                             [(:text text) (:url (:image_url image))])))
                    (doseq [[images message] [[[forged] #"not part of this conversation"]
                                              [[(assoc ref :width 41)] #"not part of this conversation"]
                                              [[(assoc ref :path "/etc/hosts")] #"invalid message"]
                                              [["/etc/hosts"] #"invalid message"]]]
                      (image/redefine! live "parensail.agent.loop/run" (with-prompt (str "(assoc prompt :images " (pr-str images) ")")))
                      (is (thrown-with-msg? Exception message (session/prompt! s prompt))))
                    (is (thrown-with-msg? Exception #"Attach it again" (session/prompt! s {:content "Look." :images [forged]})))
                    (is (= 1 (count @requests)))
                    (is (= 2 (count (:messages @(:state s))))))))))
          (finally (image/close! live)))))))

(deftest an-image-from-an-mcp-server-reaches-the-model-as-an-image-and-the-repl-as-a-placeholder
  (with-files
    (fn [_ settings]
      (let [mcp {:local {:command (str (System/getProperty "java.home") "/bin/java")
                         :args ["-cp" (System/getProperty "java.class.path") "clojure.main" "-m" "support.mcp-server"]}}
            call (str "(:content (mcp/call :local \"picture\" {:png " (pr-str (base64 red)) "}))")]
        (http/with-provider :openai-chat [(cells call) (answer "Red.")]
          (fn [connection requests]
            (with-open-session (assoc settings :connection connection :mcp mcp :approve (constantly true))
              (fn [s]
                (session/prompt! s "Draw.")
                (is (= [red-url] (urls (second @requests))))
                (is (= [{:type "text" :text "drawn"}
                        {:type "image" :image "[Image attached: PNG 40×30]"}
                        {:type "image" :error "This is not a PNG, JPEG, GIF or WebP image."}]
                       (read-string (:content (peek (pop (:messages @(:state s))))))))))))))))

(deftest a-pasted-path-becomes-a-label-only-if-it-names-an-image
  (with-files
    (fn [root _]
      (let [red-file (io/file root "my shot.png")
            told (atom [])
            server {:peer (atom {:link :link :ready? true}) :early (atom {:text "" :opened? true}) :said (atom []) :staged (atom {}) :labels (atom {})
                    :current (atom {:state (atom {:messages [{:role "user" :content "[Image 4]" :images [{}]}]})})}
            attach! (fn [text]
                      (reset! told [])
                      (#'server/attach! server {:paths (media/paths text) :text text})
                      @told)
            pasted #(vector :input (str "\033[200~" % "\033[201~"))]
        (io/copy red red-file)
        (spit (io/file root "notes.png") "text")
        (io/copy (huge-png 60000) (io/file root "bomb.png"))
        (with-redefs [link/tell! (fn [_ & message] (swap! told conj (vec message)) true)]
          (doseq [text [(str red-file) (str/replace (str red-file " ") "my shot" "my\\ shot")]
                  :let [[[op labels] input] (attach! text)
                        [[label ref]] (seq labels)]]
            (is (= :attach op))
            (is (= [:input (str label " ")] input))
            (is (= [40 30] ((juxt :width :height) ref)))
            (is (= (seq red) (seq (:bytes (get @(:staged server) (:image ref)))))))
          (is (= #{"[Image 5]" "[Image 6]"} (set (keys @(:labels server)))))
          (doseq [text [(str root "/notes.png") (str root "/missing.png") (str root) (str red-file "\n" root "/notes.png")]]
            (is (= [(pasted text)] (attach! text)) text))
          (let [text (str root "/bomb.png")
                [input [op event]] (attach! text)]
            (is (= [(pasted text) :event] [input op]))
            (is (str/includes? (:text event) "60000×60000"))))))))

(deftest a-script-prints-only-the-final-answer-even-if-earlier-replies-included-prose
  (with-files
    (fn [_ settings]
      (http/with-provider :openai-chat
        [(http/sse {:choices [{:delta {:content "Checking now." :tool_calls [{:index 0 :id "a"
                                                                              :function {:name "repl" :arguments "{\"code\":\"(+ 3 4)\"}"}}]}
                               :finish_reason "tool_calls"}]} "[DONE]")
         (answer "7\n")]
        (fn [connection requests]
          (let [trace (java.io.StringWriter.)
                stdout (binding [*err* trace]
                         (with-out-str (script/run! (assoc settings :connection connection :prompt "Give the number only."
                                                           :verbose true :yes true) nil)))]
            (is (= "7\n" stdout))
            (is (str/includes? (str trace) "(+ 3 4)"))
            (is (= "7" (:content (peek (get-in @requests [1 :body :messages])))))))))))

(deftest a-script-sends-the-files-that-its-options-name
  (with-files
    (fn [root settings]
      (io/copy red (io/file root "a.png"))
      (io/copy blue (io/file root "b.jpg"))
      (let [options (options/parse ["--image" (str root "/a.png") "--image" (str root "/b.jpg") "Compare" "them"])]
        (is (= "Compare them" (:prompt options)))
        (http/with-provider :openai-chat [(answer "Different.")]
          (fn [connection requests]
            (script/run! (merge settings options {:connection connection}) nil)
            (is (= [red-url blue-url] (urls (first @requests))))
            (is (thrown-with-msg? Exception #"No image file"
                                  (script/run! (assoc settings :connection connection :prompt "x" :image-files [(str root "/none.png")]) nil)))
            (is (= 1 (count @requests)))))
        (is (thrown-with-msg? Exception #"needs a prompt" (launch/run! {:command "" :image-files ["a.png"]})))))))

(defn- by-request
  "The terminal also asks for the model list, at any time."
  [answers]
  (fn [^HttpExchange exchange]
    ((if (= "GET" (.getRequestMethod exchange))
       (http/respond 200 {} "{\"data\":[]}")
       (ffirst (swap-vals! answers rest)))
     exchange)))

(defn- prompts [requests] (filter :body requests))

(deftest keys-and-pastes-in-the-terminal-attach-images-in-order
  (with-files
    (fn [root settings]
      (io/copy red (io/file root "red.png"))
      (http/with-provider :openai-chat (repeat (by-request (atom [(answer "First answer.") (answer "Second answer.")])))
        (fn [connection all-requests]
          (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
            (.setSize term (Size. 100 30))
            (let [current (promise)
                  shown? (fn [text] #(some (fn [row] (str/includes? (str/replace row #"\033\[[0-9;]*m" "") text))
                                           (get-in @(:state @current) [:frame :rows])))]
              (with-redefs [glass/connect (fn [options]
                                            (let [opened (assoc (glass/open term options) :close! (constantly nil))]
                                              (deliver current opened)
                                              opened))
                            ;; The clipboard of the person who runs the tests is private.
                            media/clipboard! (fn [] (Thread/sleep 300) (media/prepare blue))]
                (let [running (future (server/run (assoc settings :connection connection)))
                      send! #(glass/typed! @current %)]
                  ;; The live process starts first.
                  (is (some true? (repeatedly 5 (fn [] (await! #(and (realized? current) ((shown? "❯"))))))))
                  (send! "Mix \026and ")
                  (send! (str "\033[200~" root "/red.png\033[201~now\r"))
                  (is (await! (shown? "First answer.")))
                  (is ((shown? "▣ [Image 1] JPEG 20×10")))
                  (is ((shown? "▣ [Image 2] PNG 40×30")))
                  (let [request (first (prompts @all-requests))]
                    (is (= "Mix [Image 1] and [Image 2] now" (:text (first (:content (last (get-in request [:body :messages])))))))
                    (is (= [blue-url red-url] (urls request))))
                  (send! (str "Only text\033[200~" root "/red.png\033[201~\177\177\r"))
                  (is (await! (shown? "Second answer.")))
                  (is (= "Only text" (:content (last (get-in (second (prompts @all-requests)) [:body :messages])))))
                  (send! "(exit)\r")
                  (is (str/includes? (str (deref running 10000 nil)) "parensail resume")))))))))))

(defn- with-app
  "Runs the terminal app with a model that gives these replies. A reply of :crash
  kills the interface instead. Calls f with functions that type a line and wait for
  a text on the screen, and with the requests."
  [settings replies f]
  (let [live (promise) open image/open
        crash (fn [_]
                (.destroyForcibly ^Process (get-in @(:state @live) [:running :process]))
                (Thread/sleep 2000))]
    (http/with-provider :openai-chat (repeat (by-request (atom (replace {:crash crash} replies))))
      (fn [connection all-requests]
        (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
          (.setSize term (Size. 100 30))
          (let [current (promise)
                shown? (fn [text] (some (fn [row] (str/includes? (str/replace row #"\033\[[0-9;]*m" "") text))
                                        (get-in @(:state @current) [:frame :rows])))
                shows? (fn [text] (some true? (repeatedly 5 (fn [] (await! #(and (realized? current) (shown? text)))))))]
            (with-redefs [glass/connect (fn [options]
                                          (let [opened (assoc (glass/open term options) :close! (constantly nil))]
                                            (deliver current opened)
                                            opened))
                          image/open (fn [& args] (let [opened (apply open args)] (deliver live opened) opened))]
              (let [running (future (server/run (assoc settings :connection connection)))
                    type! #(glass/typed! @current (str % "\r"))]
                (is (shows? "❯"))
                (f type! shows? all-requests)
                (type! "(exit)")
                (is (str/includes? (str (deref running 10000 nil)) "parensail resume"))))))))))

(deftest work-goes-on-by-itself-after-the-interface-crashes
  (with-files
    (fn [_ settings]
      (with-app settings [(cells "(:state (job/start \"sleep 60\"))") :crash (cells "(mapv :state (job/list))") (answer "Went on.")]
        (fn [type! shows? all-requests]
          (type! "Start it.")
          (is (shows? "Went on."))
          (let [[_ _ continued listed] (map #(last (get-in % [:body :messages])) (prompts @all-requests))]
            (is (str/starts-with? (str (:content continued)) "Continue the interrupted task."))
            (is (str/includes? (str (:content listed)) "running") "the crash does not stop background work")))))))

(deftest a-goal-goes-on-by-itself-over-a-crash-until-its-check-agrees
  (with-files
    (fn [_ settings]
      (with-app settings [(answer "I have a plan.")
                          (cells "(goal/end :reached \"It is there.\")") (answer "Done, I think.")
                          :crash
                          (cells "(do (file/write \"done.txt\" \"x\") (goal/end :reached \"I wrote it.\"))") (answer "Now it is.")]
        (fn [type! shows? all-requests]
          (type! "(goal \"--check \\\"test -f done.txt\\\" Write done.txt\")")
          (is (shows? "Goal reached"))
          (is (.exists (io/file (:workspace settings) "done.txt")))
          (let [turns (map #(str (:content (last (get-in % [:body :messages])))) (prompts @all-requests))]
            (is (str/includes? (first turns) "Write done.txt"))
            (is (str/includes? (nth turns 3) "does not agree"))
            (is (= 6 (count turns)))))))))

(deftest a-message-of-another-agent-is-answered-after-the-interface-crashes
  (with-files
    (fn [_ settings]
      (with-app settings [:crash (answer "Went on.")]
        (fn [_ _ all-requests]
          (let [sender (str (random-uuid))
                {:keys [id secret] :as chat} (first (peers/open-chats settings sender))
                chat (assoc chat :token (peers/token secret sender))
                task (sdk/send! chat {:message-id "m" :context id :text "Fix it" :chain 1})
                ended (atom nil)]
            (is (some true? (repeatedly 5 (fn [] (await! #(:ended? (reset! ended (sdk/fetch! chat (:id task)))))))))
            (is (= ["TASK_STATE_COMPLETED" "Went on."] ((juxt :state :answer) @ended)))
            (let [turns (map #(:content (last (get-in % [:body :messages]))) (prompts @all-requests))]
              (is (= [false true] (map #(str/includes? (str %) "check what is already done") turns))))))))))

(deftest the-first-message-from-the-command-line-is-sent-once-and-as-text
  (with-files
    (fn [_ settings]
      (with-app (assoc settings :message "(+ 1 2) is a form. Explain it.") [:crash (answer "Went on.") (answer "Second answer.")]
        (fn [type! shows? all-requests]
          (is (shows? "Went on."))
          (type! "And now?")
          (is (shows? "Second answer."))
          (let [messages (get-in (last (prompts @all-requests)) [:body :messages])]
            (is (= 1 (count (filter #(= "(+ 1 2) is a form. Explain it." (:content %)) messages))))
            (is (str/starts-with? (:content (last messages)) "And now?"))))))))

(deftest a-chat-with-a-first-message-needs-the-message-a-terminal-and-no-budget
  (let [run (fn [terminal? & args]
              (with-redefs-fn {#'launch/terminal? (constantly terminal?)
                               #'launch/work (fn [opts] (select-keys opts [:chat :prompt :resume]))
                               #'setup/needed? (constantly false)}
                #(launch/run! (options/parse args))))]
    (is (= {:chat true :prompt "Fix it" :resume "abc"} (run true "--chat" "resume" "abc" "Fix" "it")))
    (is (thrown-with-msg? Exception #"needs a prompt" (run true "--chat")))
    (is (thrown-with-msg? Exception #"needs a terminal" (run false "--chat" "Fix it")))
    (is (thrown-with-msg? Exception #"contradict" (run true "--chat" "--persist" "1h" "Fix it")))))
