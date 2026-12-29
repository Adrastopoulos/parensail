(ns support.http
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [parensail.agent.loop :as agent]
            [parensail.provider :as provider])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.util.concurrent Executors]))

(def api-key "sk-test-secret")

;;; A local HTTP provider. Each request takes the next responder.

(def ^:dynamic *request*
  "What a responder answers. Requests can arrive at the same time, so the last one of
  the list can be another."
  nil)

(defn write! [^HttpExchange exchange ^String text]
  (doto (.getResponseBody exchange) (.write (.getBytes text "UTF-8")) .flush))

(defn start! [^HttpExchange exchange status length headers]
  (doseq [[header value] headers] (.add (.getResponseHeaders exchange) header value))
  (.sendResponseHeaders exchange status length))

(defn respond [status headers text]
  (fn [exchange]
    (start! exchange status 0 headers)
    (write! exchange text)))

(defn frame [event]
  (str "data: " (if (string? event) event (json/write-str event)) "\n\n"))

(defn sse [& events]
  (respond 200 {"Content-Type" "text/event-stream"} (apply str (map frame events))))

(defn with-provider
  "Calls f with a connection, which sends a failed request only once, and an atom
  with the requests."
  [protocol responders f]
  (let [requests (atom [])
        remaining (atom responders)
        executor (Executors/newCachedThreadPool)
        server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [body (slurp (.getRequestBody exchange))
                              [[responder]] (swap-vals! remaining rest)
                              request
                              {:target (str (.getRequestMethod exchange) " " (.getRequestURI exchange))
                               :headers (into {} (for [[k v] (.getRequestHeaders exchange)]
                                                   [(str/lower-case k) (first v)]))
                               :body (when (seq body) (json/read-str body :key-fn keyword))}]
                          (swap! requests conj request)
                          (try (when-not responder (throw (ex-info (str "This test has no answer for " (:target request)) {})))
                               (binding [*request* request] (responder exchange))
                               ;; The server drops an exception, and the client sees only a closed connection.
                               (catch InterruptedException e (throw e)) ; The test has ended.
                               (catch Exception e (println "The test provider failed:" (str e)) (throw e))
                               (finally (.close exchange)))))))
    (.setExecutor server executor)
    (.start server)
    (try
      (f (provider/connect {:protocol protocol :api-key api-key :retry-waits []
                            :base-url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1")})
         requests)
      (finally
        (.stop server 0)
        (.shutdownNow executor)))))

(defn complete [connection messages & {:as options}]
  (provider/complete (merge {:connection connection :model "model-a" :emit identity :tool (agent/tool nil)} options)
                     messages))

(defn error-of [f]
  (try (f) nil (catch Exception e e)))
