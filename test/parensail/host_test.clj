(ns parensail.host-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.host :as host])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest commands-use-the-selected-directory-and-cannot-run-on-refusal
  (let [dir (.toFile (Files/createTempDirectory "project" (make-array FileAttribute 0)))
        target (io/file dir "out")
        run #(host/run {:workspace (.getCanonicalPath dir) :approve %}
                       "/bin/sh" "-c" "printf '%s' \"${PARENSAIL_API_KEY-unset}\" > out; exit 7")]
    (try
      (is (thrown-with-msg? Exception #"declined" (run (constantly false))))
      (is (not (.exists target)))
      (is (= 7 (:exit (run (constantly true)))))
      (is (= "unset" (slurp target)))
      (finally (io/delete-file target true) (io/delete-file dir)))))

(deftest authorizing-one-get-does-not-authorize-a-redirect
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        paths (atom [])
        url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/start")]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (with-open [x exchange]
                          (swap! paths conj (str (.getRequestURI x)))
                          (.set (.getResponseHeaders x) "Location" "/other")
                          (.sendResponseHeaders x 302 -1)))))
    (.start server)
    (try
      (is (thrown-with-msg? Exception #"declined" (host/fetch (constantly false) url)))
      (is (empty? @paths))
      (is (= {:status 302 :location "/other" :body ""} (host/fetch #(= url (:GET %)) url)))
      (is (= ["/start"] @paths))
      (finally (.stop server 0)))))
