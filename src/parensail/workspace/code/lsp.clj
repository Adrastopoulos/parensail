(ns parensail.workspace.code.lsp
  "One connection to a language server over its standard input and output. The
  server reads untrusted files, so its messages are data with a size limit."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io BufferedInputStream IOException InputStream OutputStream]
           [java.net URI]
           [java.nio.charset StandardCharsets]
           [java.nio.file Path]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(def ^:private message-limit (* 64 1024 1024))

(defn after
  "A deadline this many milliseconds from now."
  [ms]
  (+ (System/nanoTime) (* 1000000 (long ms))))

(defn- change!
  "Every change wakes the calls that wait for an answer, for the end of an
  indexing step or for diagnostics."
  [{:keys [state]} f & args]
  (locking state
    (apply swap! state f args)
    (.notifyAll ^Object state)))

(defn wait-for
  "Waits until (ready? state) is truthy and returns that value, or nil after the
  deadline. Throws when the server stops."
  [{:keys [state]} deadline ready?]
  (locking state
    (loop []
      (let [current @state
            left (quot (- deadline (System/nanoTime)) 1000000)]
        (or (when-let [message (:stopped current)] (throw (ex-info message {::stopped true})))
            (ready? current)
            (when (pos? left)
              ;; Silence is a condition too, and nothing wakes a thread for it.
              (.wait ^Object state (min left 100))
              (recur)))))))

(defn- send! [{:keys [^LinkedBlockingQueue outbox]} message]
  (.put outbox (assoc message :jsonrpc "2.0")))

(defn notify! [connection method params]
  (send! connection {:method method :params params}))

(defn- answer
  "The result for a request of the server, or nil if the client has no such method."
  [{:keys [folders settings]} method params]
  (case method
    "workspace/configuration" {:result (mapv #(get settings (:section %)) (:items params))}
    "workspace/applyEdit" {:result {:applied false :failureReason "This client only reads."}}
    "workspace/workspaceFolders" {:result folders}
    ;; clojure-lsp asks this when it cannot find libraries, and reads no source
    ;; at all without an answer.
    "window/showMessageRequest" {:result (some #(when (= "Ignore" (:title %)) %) (:actions params))}
    ("client/registerCapability" "client/unregisterCapability" "window/workDoneProgress/create"
                                 "workspace/diagnostic/refresh"
                                 "workspace/semanticTokens/refresh" "workspace/inlayHint/refresh"
                                 "workspace/codeLens/refresh" "workspace/foldingRange/refresh"
                                 "workspace/inlineValue/refresh") {:result nil}
    {:error {:code -32601 :message (str "Unsupported: " method)}}))

(defn- progress [state {:keys [token value]}]
  (case (:kind value)
    ;; gopls shows a project that it cannot load as a step without an end.
    "begin" (let [title (str (:title value))]
              (if (str/starts-with? title "Error")
                (assoc state :problem (str title ": " (:message value)))
                (assoc-in state [:active token] title)))
    "end" (let [now (System/nanoTime)]
            (cond-> (-> state (update :active dissoc token) (assoc :quiet-since now))
              (:checks-on-save state) (assoc-in [:ended token] now)))
    state))

(defn uri [path] (.toASCIIString (.toUri (Path/of path (make-array String 0)))))

(defn path
  "The normal path that a file URI names, or nil for another address."
  [uri]
  (try (let [uri (URI/create uri)]
         (when (= "file" (.getScheme uri)) (str (.normalize (Path/of uri)))))
       (catch IllegalArgumentException _ nil)))

(defn- received! [connection {:keys [id method params] :as message}]
  (cond
    (and method (some? id))
    (do (when (= "client/registerCapability" method)
          (change! connection update :registered into (map :method) (:registrations params)))
        (when (and (= "window/showMessageRequest" method) (<= (:type params 3) 2))
          (change! connection assoc :problem (first (str/split-lines (str (:message params))))))
        (send! connection (assoc (answer connection method params) :id id)))
    (= "$/progress" method) (change! connection progress params)
    (= "experimental/serverStatus" method) (change! connection assoc :status params)
    (= "textDocument/publishDiagnostics" method)
    (change! connection assoc-in [:diagnostics (path (:uri params))]
             (assoc (select-keys params [:version :diagnostics]) :at (System/nanoTime)))
    (and (= "window/logMessage" method) (:ready-message connection))
    (when (re-find (:ready-message connection) (str (:message params))) (change! connection assoc :announced? true))
    (and method (= method (:ready-method connection))) (change! connection assoc :announced? true)
    (and (= "window/showMessage" method) (= 1 (:type params)))
    (change! connection assoc :problem (str (:message params)))
    method nil
    :else (change! connection (fn [state]
                                (if (contains? (:waiting state) id)
                                  (assoc-in state [:answers id] message)
                                  state)))))

(defn- header [^InputStream in]
  (let [line (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond
          (neg? c) nil
          (= c 10) (str/trim (str line))
          (> (.length line) 8192) (throw (IOException. "The server does not speak the language server protocol."))
          :else (do (.append line (char c)) (recur)))))))

(defn- read-message [^InputStream in]
  (loop [size nil]
    (when-let [line (header in)]
      (if (str/blank? line)
        (if-not size
          (recur nil)
          (do (when (> size message-limit) (throw (IOException. "The server sent a message over 64 MiB.")))
              (let [body (.readNBytes in size)]
                (when (= size (alength body))
                  (json/read-str (String. body StandardCharsets/UTF_8) :key-fn keyword)))))
        (recur (if-let [[_ n] (re-matches #"(?i)content-length:\s*(\d{1,9})" line)] (parse-long n) size))))))

(defn- write-messages! [^Process process ^LinkedBlockingQueue outbox]
  ;; A server that stopped reading must block neither a turn nor its cancellation.
  (try
    (with-open [^OutputStream out (io/output-stream (.getOutputStream process))]
      (loop []
        (let [message (.take outbox)]
          (when-not (= ::end message)
            (let [body (.getBytes (json/write-str message :escape-unicode false) StandardCharsets/UTF_8)]
              (.write out (.getBytes (str "Content-Length: " (alength body) "\r\n\r\n") StandardCharsets/US_ASCII))
              (.write out body)
              (when (.isEmpty outbox) (.flush out))
              (recur))))))
    ;; The reader reports why the server ended.
    (catch IOException _)))

(defn- last-lines [^Process process]
  (with-open [lines (io/reader (.getErrorStream process) :encoding "UTF-8")]
    (str/join "\n" (reduce (fn [kept line] (conj (if (< (count kept) 12) kept (subvec kept 1))
                                                 (subs line 0 (min 300 (count line)))))
                           [] (line-seq lines)))))

(defn- stopped-text [name ^Process process errors failure]
  (let [exited? (.waitFor process 1 TimeUnit/SECONDS)
        lines (deref errors 1000 nil)]
    (str "The " name " server stopped"
         (when exited? (str " with exit status " (.exitValue process))) "."
         (when failure (str " " (or (ex-message failure) (.getSimpleName (class failure)))))
         (when-not (str/blank? lines) (str "\n" lines)))))

(def ^:private client-capabilities
  {:general {:positionEncodings ["utf-16"]}
   :window {:workDoneProgress true}
   :workspace {:configuration true :workspaceFolders true :symbol {} :didChangeWatchedFiles {:dynamicRegistration true}}
   :textDocument {:synchronization {} :references {} :definition {:linkSupport true} :implementation {:linkSupport true}
                  :documentSymbol {:hierarchicalDocumentSymbolSupport true}
                  :publishDiagnostics {:versionSupport true} :diagnostic {:dynamicRegistration true}}
   ;; rust-analyzer has no other signal for the end of its analysis.
   :experimental {:serverStatusNotification true}})

(defn- begin!
  "Sends a request. Its answer comes to the state under the returned number."
  [{:keys [state] :as connection} method params]
  (let [id (:next (locking state (swap! state (fn [{n :next :as s}] (-> s (assoc :next (inc n)) (update :waiting conj (inc n)))))))]
    (send! connection {:id id :method method :params params})
    id))

(defn- take-answer! [connection id]
  (change! connection #(-> % (update :waiting disj id) (update :answers dissoc id))))

(defn connect
  "Takes a started process and does not wait for it. :parent is our process
  number, which a server in the sandbox cannot look up. :ready-message matches the
  log line of a server that tells only there when it knows the project's files, and
  :ready-method is a message for that. :settings has the values of the sections that
  a server asks for."
  [^Process process {:keys [name root parent options settings ready-message ready-method checks-on-save]}]
  (let [folders [{:uri (uri root) :name (str (.getFileName (Path/of root (make-array String 0))))}]
        connection {:process process :outbox (LinkedBlockingQueue.) :folders folders :settings settings
                    :ready-message ready-message :ready-method ready-method
                    :state (atom {:next 0 :waiting #{} :answers {} :active {} :registered #{} :diagnostics {}
                                  :checks-on-save checks-on-save :quiet-since (System/nanoTime)})}
        errors (future (last-lines process))]
    (Thread/startVirtualThread #(write-messages! process (:outbox connection)))
    (Thread/startVirtualThread
     (fn []
       (let [failure (try (with-open [in (BufferedInputStream. (.getInputStream process))]
                            (loop []
                              (when-let [message (read-message in)]
                                (received! connection message)
                                (recur))))
                          (catch Throwable e (.destroyForcibly process) e))]
         (.put ^LinkedBlockingQueue (:outbox connection) ::end)
         (change! connection assoc :stopped (stopped-text name process errors failure)))))
    (assoc connection :initialize
           (begin! connection "initialize"
                   {:processId parent :clientInfo {:name "parensail"} :rootUri (uri root) :rootPath root
                    :workspaceFolders folders :capabilities client-capabilities :initializationOptions options}))))

(defn initialized?
  "Waits for the answer to the first request, also in a later call. Returns
  whether the server can take others. Several threads can wait for the same server."
  [{:keys [state initialize] :as connection} deadline]
  (when (wait-for connection deadline #(or (:capabilities %) (get-in % [:answers initialize])))
    ;; Only one of them says that we are ready, and before any other request.
    (locking state
      (when-let [{:keys [result error]} (get-in @state [:answers initialize])]
        (when error (throw (ex-info (str "The server did not start: " (:message error)) {})))
        (notify! connection "initialized" {})
        (take-answer! connection initialize)
        (change! connection assoc :capabilities (:capabilities result {}) :quiet-since (System/nanoTime))))
    true))

(defn request!
  "Returns the answer, with :result or :error, or nil after the deadline. An
  interrupted or late request is cancelled, and the server stays."
  [connection method params deadline]
  (let [id (begin! connection method params)
        cancel! #(notify! connection "$/cancelRequest" {:id id})]
    (try
      (or (wait-for connection deadline #(get-in % [:answers id]))
          (cancel!))
      (catch InterruptedException e (cancel!) (throw e))
      (finally (take-answer! connection id)))))

(defn say-goodbye!
  "Lets the server save its state and end, for up to five seconds."
  [{:keys [^Process process ^LinkedBlockingQueue outbox] :as connection}]
  (begin! connection "shutdown" nil)
  (notify! connection "exit" nil)
  (.put outbox ::end)
  (-> (.onExit process) (.completeOnTimeout nil 5 TimeUnit/SECONDS) .join))
