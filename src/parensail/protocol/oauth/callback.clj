(ns parensail.protocol.oauth.callback
  "Receives the answer of one browser sign-in on this computer."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net BindException InetAddress InetSocketAddress URI URLDecoder]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent Executor]))

(defn- parameters [^String query]
  (try
    (into {} (for [pair (str/split (or query "") #"&")
                   :let [[k v] (str/split pair #"=" 2)]
                   :when v]
               [(keyword (URLDecoder/decode ^String k StandardCharsets/UTF_8)) (URLDecoder/decode ^String v StandardCharsets/UTF_8)]))
    (catch IllegalArgumentException _ {})))

(def ^:private template (slurp (io/resource "parensail/protocol/oauth/callback.html")))

(defn- reply! [^HttpExchange exchange status title text]
  (let [escaped #(str/escape % {\& "&amp;" \< "&lt;" \> "&gt;"})
        body (.getBytes (-> ^String template (str/replace "{{title}}" (escaped title)) (str/replace "{{text}}" (escaped text)))
                        StandardCharsets/UTF_8)]
    (doto (.getResponseHeaders exchange)
      (.set "Content-Type" "text/html; charset=utf-8")
      (.set "Content-Security-Policy" "default-src 'none'; style-src 'unsafe-inline'; img-src data:; base-uri 'none'; form-action 'none'; frame-ancestors 'none'")
      (.set "Cache-Control" "no-store")
      (.set "Referrer-Policy" "no-referrer")
      (.set "Connection" "close"))
    (.sendResponseHeaders exchange status (alength body))
    (with-open [out (.getResponseBody exchange)] (.write out body))))

(defn- handler [{:keys [name path state answer succeeded? shown]}]
  (reify HttpHandler
    (handle [_ exchange]
      (with-open [exchange exchange]
        (let [uri (.getRequestURI exchange)
              given (parameters (.getRawQuery uri))]
          (cond
            ;; Browsers also ask for an icon.
            (or (not= path (.getPath uri)) (not= "GET" (.getRequestMethod exchange))) (reply! exchange 404 "Nothing here" "You can close this tab.")
            ;; Some services leave out the state when the person declines.
            (not (deliver answer (if (= state (:state given (when (:error given) state))) given {:wrong-state? true})))
            (reply! exchange 410 "This sign-in has ended" "You can close this tab.")
            ;; The page waits for the token, so that it can say how the sign-in ended.
            :else (try
                    (if @succeeded?
                      (reply! exchange 200 (str "Signed in to " name) "You can close this tab.")
                      (reply! exchange 400 (str "Could not sign in to " name) "Return to Parensail to see why."))
                    (finally (deliver shown true)))))))))

(defn listen!
  "Starts to listen for the answer with this state to the sign-in at name. Returns
  the :redirect-uri and :await!, which takes milliseconds and returns the parameters
  or nil. The page in the browser says that the sign-in failed, unless :succeed!
  comes before :close!."
  [{:keys [port redirect-uri]} name state]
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
        answer (promise), succeeded? (promise), shown (promise)]
    (.createContext server "/" (handler {:name name :path path :state state :answer answer :succeeded? succeeded? :shown shown}))
    ;; A page that waits does not hold up the next request.
    (.setExecutor server (reify Executor (execute [_ task] (Thread/startVirtualThread task))))
    (.start server)
    {:redirect-uri redirect-uri
     :await! (fn [ms] (deref answer ms nil))
     :succeed! #(deliver succeeded? true)
     :close! (fn []
               (deliver succeeded? false)
               (try
                 ;; The browser gets its page before the connection ends.
                 (when (realized? answer) (deref shown 2000 nil))
                 (finally (.stop server 0))))}))
