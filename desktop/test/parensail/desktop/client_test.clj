(ns parensail.desktop.client-test
  "The client against a real bridge process. The process only passes lines on, so each
  test plays the other side and decides when a reply arrives."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.desktop.client :as client])
  (:import [java.io BufferedReader InputStreamReader]
           [java.lang ProcessHandle]
           [java.net InetAddress ServerSocket Socket]
           [java.util.concurrent CompletableFuture TimeUnit]))

(def ^:private limit-ms
  "Only a failing test waits this long."
  10000)

(def ^:private relay
  "Tells its process ID, then passes bytes on in both directions. It ends with either side.
  With 'stubborn' it starts a child, and neither the end of its input nor SIGTERM ends it."
  "import os, signal, socket, subprocess, sys, threading, time
link = socket.create_connection(('127.0.0.1', int(sys.argv[1])))
stubborn = sys.argv[2:] == ['stubborn']
if stubborn:
    signal.signal(signal.SIGTERM, signal.SIG_IGN)
    subprocess.Popen(['sleep', '60'])
link.sendall(b'%d\\n' % os.getpid())
def replies():
    while data := link.recv(65536): os.write(1, data)
    os._exit(0)
threading.Thread(target=replies, daemon=True).start()
while data := os.read(0, 65536): link.sendall(data)
if stubborn: time.sleep(60)
os._exit(0)
")

(defn- wait-for
  "The state as soon as it fits, or nil after the limit."
  [{:keys [state]} fits?]
  (let [found (promise)
        k (Object.)]
    (add-watch state k (fn [_ _ _ now] (when (fits? now) (deliver found now))))
    (try
      (when (fits? @state) (deliver found @state))
      (deref found limit-ms nil)
      (finally (remove-watch state k)))))

(defn- accept!
  "The other end of the next bridge that starts."
  [^ServerSocket door]
  (let [^Socket socket (doto (.accept door) (.setSoTimeout limit-ms))
        in (BufferedReader. (InputStreamReader. (.getInputStream socket) "UTF-8"))]
    {:socket socket :in in :pid (parse-long (.readLine in))}))

(defn- raw! [{:keys [^Socket socket]} ^String text]
  (doto (.getOutputStream socket) (.write (.getBytes text "UTF-8")) (.flush)))

(defn- tell! [side message]
  (raw! side (str (json/write-str message) "\n")))

(defn- next! [{:keys [^BufferedReader in]}]
  (some-> (.readLine in) (json/read-str :key-fn keyword)))

(defn- expect!
  "The next request, which must be this operation."
  [side op]
  (let [request (next! side)]
    (is (= op (:op request)))
    request))

(defn- result! [side request value]
  (tell! side {:id (:id request) :result value}))

(defn- summary [id]
  {:id id :workspace "/work" :title (str "Chat " id) :state "idle" :model nil :jobs 0 :quietSeconds nil :attachable true})

(defn- view [id generation cursor & texts]
  (assoc (summary id)
         :generation generation :cursor cursor
         :messages (vec (map-indexed (fn [i text] {:role "user" :text text :id (str i) :failed false}) texts))
         :question nil :activity [] :meter {:input 3 :dollars nil} :running nil))

(defn- update-of [{:keys [id generation cursor] :as view}]
  {:event "update" :chat id :generation generation :cursor cursor :view view})

(defn- texts [state]
  (mapv :text (get-in state [:view :messages])))

(defn- with-client [f & words]
  (with-open [door (ServerSocket. 0 5 (InetAddress/getLoopbackAddress))]
    (.setSoTimeout door limit-ms)
    (let [quits (atom 0)
          {:keys [close!] :as opened}
          (client/open! (into ["python3" "-c" relay (str (.getLocalPort door))] words) "studio" #(swap! quits inc))]
      (try
        (f (assoc opened :door door :quits quits))
        (finally (.get ^CompletableFuture (close!) limit-ms TimeUnit/MILLISECONDS))))))

(defn- connect! [{:keys [door] :as client}]
  (let [side (accept! door)]
    (result! side (expect! side "list") [(summary "a") (summary "b")])
    (is (wait-for client :connected))
    side))

(defn- show! [{:keys [dispatch!] :as client} side view]
  (dispatch! {:type :select :chat (:id view)})
  (result! side (expect! side "watch") view)
  (is (wait-for client #(= view (:view %)))))

(defn- barrier!
  "Returns after the client has handled everything that this side has sent before."
  [{:keys [dispatch!] :as client} side]
  (let [title (str (random-uuid))]
    (dispatch! {:type :refresh})
    (let [request (expect! side "list")]
      (when (:selected @(:state client)) (expect! side "watch"))
      (result! side request [(assoc (summary "a") :title title) (summary "b")])
      (is (wait-for client #(= title (get-in % [:chats 0 :title])))))))

(deftest connects-and-shows-a-chat
  (with-client
    (fn [{:keys [state door dispatch!] :as client}]
      (is (and (:pending @state) (empty? (:chats @state)) (nil? (:view @state))))
      (let [side (accept! door)
            request (expect! side "list")]
        (is (false? (:connected @state)) "a started program is not yet a connection")
        (result! side request [(summary "a")])
        (is (= [(summary "a")] (:chats (wait-for client :connected))))
        (is (false? (:pending @state)))
        (show! client side (view "a" "g" 0 "Grüße 🌍\nzwei"))
        (is (= {:input 3 :dollars nil} (get-in @state [:view :meter])) "an unknown value stays unknown")
        (testing "opening details does not change the chat, pending requests or draft"
          (dispatch! {:type :draft :text "Not yet"})
          (let [before @state]
            (dispatch! {:type :toggle-details})
            (is (= (assoc before :details? true) @state))
            (dispatch! {:type :toggle-details})
            (is (= before @state))))
        (testing "an update replaces the view and the summary in the list"
          (tell! side (update-of (assoc (view "a" "g" 1 "one" "two") :state "works")))
          (is (= ["one" "two"] (texts (wait-for client #(= 1 (get-in % [:view :cursor]))))))
          (is (= "works" (get-in @state [:chats 0 :state]))))
        (dispatch! {:type :filter :text "abc"})
        (is (= "abc" (:filter @state)))))))

(deftest views-never-go-back
  (with-client
    (fn [{:keys [state dispatch!] :as client}]
      (let [side (connect! client)]
        (show! client side (view "a" "g1" 5 "five"))
        (tell! side (update-of (view "a" "g1" 4 "four")))
        (barrier! client side)
        (is (= ["five"] (texts @state)))
        (tell! side (update-of (view "a" "g2" 0 "new owner")))
        (is (wait-for client #(= ["new owner"] (texts %))))
        (tell! side (update-of (view "a" "g1" 9 "old owner")))
        (barrier! client side)
        (is (= ["new owner"] (texts @state)))
        (testing "and an action goes to the owner of the view"
          (dispatch! {:type :stop})
          (is (= {:op "stop" :chat "a" :generation "g2"} (dissoc (expect! side "stop") :id))))))))

(deftest late-replies-do-not-change-another-chat
  (with-client
    (fn [{:keys [state dispatch!] :as client}]
      (let [side (connect! client)]
        (dispatch! {:type :select :chat "a"})
        (let [late (expect! side "watch")]
          (dispatch! {:type :select :chat "b"})
          (is (= "a" (:chat (expect! side "unwatch"))))
          (result! side (expect! side "watch") (view "b" "h" 1 "b"))
          (is (wait-for client :view))
          (result! side late (view "a" "g" 7 "a"))
          (tell! side (update-of (view "a" "g" 8 "a")))
          (barrier! client side)
          (is (= ["b" ["b"] nil] ((juxt :selected texts :error) @state))))
        (testing "nor does a chat that opens after the operator went on"
          (dispatch! {:type :open :workspace "/new"})
          (dispatch! {:type :open :workspace "/new"})
          (let [request (expect! side "open")]
            (is (:pending @state))
            (dispatch! {:type :select :chat "a"})
            (expect! side "unwatch")
            (expect! side "watch")
            (result! side request (summary "c"))
            (expect! side "list")
            (is (= "a" (:selected (wait-for client #(= 3 (count (:chats %)))))))))))))

(deftest opening-a-chat-selects-it-and-keeps-the-draft
  (with-client
    (fn [{:keys [state dispatch!] :as client}]
      (let [side (connect! client)]
        (dispatch! {:type :draft :text "first words"})
        (dispatch! {:type :open :workspace "/new" :chat "saved"})
        (let [request (expect! side "open")]
          (is (= {:op "open" :workspace "/new" :chat "saved"} (dissoc request :id)))
          (result! side request (summary "saved")))
        (is (= "saved" (:chat (expect! side "watch"))))
        (is (= ["saved" "first words" false] ((juxt :selected :draft :pending) (wait-for client :selected))))
        (is (= "first words" (:draft @state)))))))

(deftest drafts-belong-to-their-chat
  (with-client
    (fn [{:keys [state dispatch!] :as client}]
      (let [side (connect! client)]
        (show! client side (view "a" "g" 0))
        (dispatch! {:type :send})
        (dispatch! {:type :draft :text "for a"})
        (dispatch! {:type :send})
        (dispatch! {:type :send})
        (let [request (expect! side "send")]
          (is (= {:op "send" :chat "a" :generation "g" :text "for a"} (dissoc request :id)))
          (is (= ["for a" true] ((juxt :draft :pending) @state)) "the draft stays until the reply")
          (dispatch! {:type :select :chat "b"})
          (is (= ["" false] ((juxt :draft :pending) @state)))
          (dispatch! {:type :draft :text "for b"})
          (is (= "unwatch" (:op (next! side))) "a second click sent nothing")
          (result! side (expect! side "watch") (view "b" "h" 0))
          (result! side request true)
          (barrier! client side)
          (is (= "for b" (:draft @state)))
          (dispatch! {:type :select :chat "a"})
          (is (= "" (:draft @state)))
          (expect! side "unwatch")
          (result! side (expect! side "watch") (view "a" "g" 1))
          (is (wait-for client :view)))
        (testing "what the operator writes during a send is a new draft"
          (dispatch! {:type :draft :text "one"})
          (dispatch! {:type :send})
          (dispatch! {:type :draft :text "two"})
          (result! side (expect! side "send") true)
          (is (= "two" (:draft (wait-for client (complement :pending))))))
        (testing "a message that failed stays as the draft"
          (dispatch! {:type :send})
          (tell! side {:id (:id (expect! side "send")) :error "The chat is full."})
          (let [{:keys [draft error]} (wait-for client :error)]
            (is (= "two" draft))
            (is (str/includes? error "The chat is full."))))))))

(deftest a-failed-watch-blocks-mutations-until-the-current-owner-answers
  (with-client
    (fn [{:keys [dispatch! state] :as client}]
      (let [side (connect! client)]
        (show! client side (assoc (view "a" "old" 1 "last") :closable true))
        (tell! side {:event "unavailable" :chat "a" :generation "old"})
        (is (wait-for client #(get-in % [:view :stale])))
        (dispatch! {:type :draft :text "keep"})
        (dispatch! {:type :send})
        (dispatch! {:type :close})
        (dispatch! {:type :refresh})
        (result! side (expect! side "list") [(summary "a")])
        (result! side (expect! side "watch") (assoc (view "a" "new" 1 "here") :closable true))
        (is (wait-for client #(= ["here"] (texts %))))
        (is (= "keep" (:draft @state)))
        (dispatch! {:type :close})
        (let [request (expect! side "close")]
          (is (= ["a" "new"] ((juxt :chat :generation) request)))
          (result! side request true))
        (expect! side "unwatch")
        (result! side (expect! side "list") [])
        (is (wait-for client #(and (nil? (:selected %)) (empty? (:chats %)))))))))

(deftest a-lost-send-is-unknown-and-not-repeated
  (with-client
    (fn [{:keys [state dispatch! door] :as client}]
      (let [side (connect! client)]
        (show! client side (view "a" "g" 3 "last"))
        (dispatch! {:type :draft :text "precious"})
        (dispatch! {:type :send})
        (expect! side "send")
        ;; The end cuts off a message, which is no error of its own.
        (raw! side "{\"event\":\"upd")
        (.close ^Socket (:socket side))
        (let [{:keys [draft error pending] :as lost} (wait-for client (complement :connected))]
          (is (= ["precious" false ["last"]] [draft pending (texts lost)]))
          (is (str/includes? error "unknown whether the message arrived"))))
      (testing "without a connection nothing is sent or queued"
        (dispatch! {:type :send})
        (dispatch! {:type :stop})
        (is (= ["precious" false] ((juxt :draft :pending) @state))))
      (testing "a new connection only reads"
        (dispatch! {:type :reconnect})
        (let [side (accept! door)
              listed (expect! side "list")
              watched (expect! side "watch")]
          (is (= "a" (:chat watched)))
          (result! side listed [(summary "a")])
          (is (wait-for client :connected))
          (dispatch! {:type :send})
          (is (str/includes? (:error @state) "has not loaded"))
          ;; Another connection can count from the start again.
          (result! side watched (view "a" "g" 0 "now"))
          (is (wait-for client #(= ["now"] (texts %))))
          (is (str/includes? (:error @state) "unknown whether the message arrived"))
          (dispatch! {:type :send})
          (result! side (expect! side "send") true)
          (is (= "" (:draft (wait-for client (complement :pending)))))
          (is (nil? (:error @state))))))))

(deftest answers-only-the-question-that-shows
  (with-client
    (fn [{:keys [state dispatch!] :as client}]
      (let [side (connect! client)]
        (show! client side (assoc (view "a" "g" 0) :question {:id "q" :text "Run it?" :folder "/work"}))
        (dispatch! {:type :answer :chat "b" :question "q" :allow true})
        (dispatch! {:type :answer :chat "a" :question "old" :allow true})
        (is (str/includes? (:error @state) "no longer open"))
        (dispatch! {:type :answer :chat "a" :question "q" :allow false})
        (let [request (expect! side "answer")]
          (is (= {:op "answer" :chat "a" :generation "g" :question "q" :allow false} (dissoc request :id)))
          (is (nil? (:error @state)))
          (result! side request false)
          (is (str/includes? (:error (wait-for client :error)) "had no effect")))))))

(deftest a-silent-bridge-leaves-the-outcome-unknown
  (with-client
    (fn [{:keys [dispatch!] :as client}]
      (let [side (connect! client)]
        (show! client side (view "a" "g" 0))
        (dispatch! {:type :draft :text "slow"})
        (with-redefs-fn {#'client/request-limit-ms 50} #(dispatch! {:type :send}))
        (let [request (expect! side "send")
              {:keys [draft pending connected]} (wait-for client :error)]
          (is (= ["slow" false true] [draft pending connected]))
          (testing "until its late reply"
            (result! side request true)
            (is (= "" (:draft (wait-for client (comp nil? :error)))))))))))

(deftest failures-of-the-bridge
  (testing "a program that does not exist"
    (let [{:keys [close!] :as client} (client/open! ["/no/such/bridge"] "studio" (fn []))]
      (is (str/includes? (:error (wait-for client :error)) "/no/such/bridge"))
      (is (= [false false] ((juxt :connected :pending) @(:state client))))
      (.get ^CompletableFuture (close!) limit-ms TimeUnit/MILLISECONDS)))
  (testing "a program that ends at once"
    (let [{:keys [close!] :as client} (client/open! ["python3" "-c" ""] "studio" (fn []))]
      (is (str/includes? (:error (wait-for client :error)) "did not connect"))
      (.get ^CompletableFuture (close!) limit-ms TimeUnit/MILLISECONDS)))
  (testing "output that is not the protocol, which the error does not repeat"
    (with-client
      (fn [client]
        (raw! (connect! client) "secret words\n")
        (let [{:keys [error]} (wait-for client (complement :connected))]
          (is (str/includes? error "cannot read"))
          (is (not (str/includes? error "secret")))))))
  (testing "a view with a wrong shape"
    (with-client
      (fn [{:keys [dispatch! state] :as client}]
        (let [side (connect! client)]
          (dispatch! {:type :select :chat "a"})
          (result! side (expect! side "watch") (assoc (view "a" "g" 0) :messages [{:text 1}]))
          (is (wait-for client :error))
          (is (= [true nil] ((juxt :connected :view) @state))))))))

(deftest detach-and-quit-end-only-the-bridge
  (with-client
    (fn [{:keys [state dispatch! quits] :as client}]
      (let [side (connect! client)]
        (show! client side (view "a" "g" 0 "text"))
        (dispatch! {:type :draft :text "kept"})
        (dispatch! {:type :detach})
        (is (nil? (next! side)) "no request ends the host")
        (is (= [false false nil "a" "kept" ["text"]]
               ((juxt :connected :pending :error :selected :draft texts) @state))))
      (dispatch! {:type :reconnect})
      (let [{:keys [pid] :as side} (connect! client)
            done (promise)]
        (expect! side "watch")
        (add-watch quits :done (fn [& _] (deliver done (.isPresent (ProcessHandle/of pid)))))
        (dispatch! {:type :quit})
        (dispatch! {:type :quit})
        (is (nil? (next! side)))
        (is (false? (deref done limit-ms :late)) "the bridge has ended before the app quits")
        (is (= 1 @quits))
        (is (= "kept" (:draft @state)))))))

(deftest close-ends-a-bridge-that-does-not-listen
  (with-redefs-fn {#'client/exit-limit-ms 100}
    #(with-client
       (fn [{:keys [close!] :as client}]
         (let [{:keys [pid]} (connect! client)
               ^ProcessHandle bridge (.get (ProcessHandle/of pid))
               children (with-open [found (.children bridge)] (vec (iterator-seq (.iterator found))))]
           (try
             (.get ^CompletableFuture (close!) limit-ms TimeUnit/MILLISECONDS)
             (is (not (.isAlive bridge)))
             (is (= [true] (map (fn [^ProcessHandle child] (.isAlive child)) children)) "a host that it started goes on")
             (finally (run! (fn [^ProcessHandle child] (.destroy child)) children)))))
       "stubborn")))
