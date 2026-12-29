(ns parensail.protocol.oauth.callback
  "Receives the answer of one browser sign-in on this computer."
  (:require [clojure.string :as str])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net BindException InetAddress InetSocketAddress URI URLDecoder]
           [java.nio.charset StandardCharsets]))

(defn- parameters [^String query]
  (try
    (into {} (for [pair (str/split (or query "") #"&")
                   :let [[k v] (str/split pair #"=" 2)]
                   :when v]
               [(keyword (URLDecoder/decode ^String k StandardCharsets/UTF_8)) (URLDecoder/decode ^String v StandardCharsets/UTF_8)]))
    (catch IllegalArgumentException _ {})))

(defn- reply! [^HttpExchange exchange status ^String text]
  (let [body (.getBytes text StandardCharsets/UTF_8)]
    (doto (.getResponseHeaders exchange)
      (.set "Content-Type" "text/plain; charset=utf-8")
      (.set "Cache-Control" "no-store")
      (.set "Referrer-Policy" "no-referrer")
      (.set "Connection" "close"))
    (.sendResponseHeaders exchange status (alength body))
    (with-open [out (.getResponseBody exchange)] (.write out body))))

(defn- handler [path state answer]
  (reify HttpHandler
    (handle [_ exchange]
      (with-open [exchange exchange]
        (let [uri (.getRequestURI exchange)
              given (parameters (.getRawQuery uri))]
          (cond
            ;; Browsers also ask for an icon.
            (or (not= path (.getPath uri)) (not= "GET" (.getRequestMethod exchange))) (reply! exchange 404 "Not found.")
            (realized? answer) (reply! exchange 410 "This sign-in has ended.")
            ;; Some services leave out the state when the person declines.
            (not= state (:state given (when (:error given) state))) (do (reply! exchange 400 "This answer is not for the current sign-in. Return to Parensail.")
                                                                        (deliver answer {:wrong-state? true}))
            (:error given) (do (reply! exchange 200 "The sign-in did not succeed. Return to Parensail.")
                               (deliver answer given))
            :else (do (reply! exchange 200 "Parensail has the answer. You can close this page.")
                      (deliver answer given))))))))

(defn listen!
  "Starts to listen for the answer with this state. Returns the :redirect-uri,
  :await!, which takes milliseconds and returns the parameters or nil, and :close!."
  [{:keys [port redirect-uri]} state]
  (let [configured (when redirect-uri
                     (or (try (URI/create redirect-uri) (catch IllegalArgumentException _ nil))
                         (throw (ex-info "Expected an address for :redirect-uri." {}))))
        port (or port (when configured (.getPort ^URI configured)) 0)
        _ (when-not (and (int? port) (<= 0 port 65535))
            (throw (ex-info "Set :port to the local port that receives the sign-in." {})))
        _ (when (and configured
                     (not (and (= "http" (.getScheme ^URI configured))
                               (#{"127.0.0.1" "localhost"} (.getHost ^URI configured))
                               (pos? port) (= port (.getPort ^URI configured))
                               (not (.getUserInfo ^URI configured)) (not (.getFragment ^URI configured))
                               (not (.getQuery ^URI configured)))))
            (throw (ex-info "Use an HTTP loopback :redirect-uri with the same explicit port as the listener." {})))
        ^HttpServer server
        (try (HttpServer/create (InetSocketAddress. (InetAddress/getByName "127.0.0.1") (int port)) 0)
             (catch BindException _
               (throw (ex-info (str "Port " port " is in use. Close the program that uses it and sign in again.") {}))))
        redirect-uri (or redirect-uri (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/callback"))
        path (or (not-empty (.getPath (URI/create redirect-uri))) "/")
        answer (promise)]
    (.createContext server "/" (handler path state answer))
    (.start server)
    {:redirect-uri redirect-uri
     :await! (fn [ms] (deref answer ms nil))
     :close! #(.stop server 0)}))
