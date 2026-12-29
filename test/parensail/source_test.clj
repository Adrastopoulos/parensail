(ns parensail.source-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.workspace.web :as web])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]))

(deftest reading-source-windows-never-repeats-requests-or-follows-redirects
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        base (str "http://127.0.0.1:" (.getPort (.getAddress server)))
        article (str base "/article")
        redirect (str base "/redirect")
        seen (atom [])
        calls (atom [])
        permit? (atom false)
        open (web/page-reader #(do (swap! calls conj (:GET %)) @permit?))
        text (str "first" (.repeat " 雪" 11000) " end")
        body (.getBytes (str "<title>Docs &amp; API</title><p>" text "</p><script>hidden</script>")
                        StandardCharsets/UTF_8)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (with-open [response exchange]
                          (let [path (str (.getRequestURI response))]
                            (swap! seen conj path)
                            (if (= path "/redirect")
                              (do (.set (.getResponseHeaders response) "Location" "/private")
                                  (.sendResponseHeaders response 302 -1))
                              (do (.set (.getResponseHeaders response) "Content-Type" "text/html; charset=utf-8")
                                  (.sendResponseHeaders response 200 (alength body))
                                  (.write (.getResponseBody response) body))))))))
    (.start server)
    (try
      (is (thrown? clojure.lang.ExceptionInfo (open article)))
      (is (empty? @seen))
      (reset! permit? true)
      (let [first-part (open article)
            second-part (open article (:next first-part))]
        (is (= "Docs & API" (:title first-part)))
        (is (= text (str (:text first-part) (:text second-part))))
        (is (nil? (:next second-part)))
        (is (= ["/article"] @seen))
        (is (thrown? clojure.lang.ExceptionInfo (open redirect 0)))
        (is (thrown? clojure.lang.ExceptionInfo (open article -1)))
        (is (thrown? clojure.lang.ExceptionInfo ((web/page-reader (constantly true)) article 0))))
      (is (= {:status 302 :url redirect :headers {"location" "/private"} :location "/private"} (open redirect)))
      (is (thrown? clojure.lang.ExceptionInfo (open article 0)))
      (is (= [article article redirect] @calls))
      (is (= ["/article" "/redirect"] @seen))
      (finally (.stop server 0)))))
