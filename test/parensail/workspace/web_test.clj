(ns parensail.workspace.web-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.protocol.mcp :as mcp]
            [support.mcp-server :as server]
            [parensail.repl.host :as repl]
            [parensail.workspace.web :as web])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]))

(defn- with-endpoint
  "Serves MCP over HTTP. respond maps the Authorization header to a tool result.
  Calls f with the address and an atom of the requests: a method or tool call."
  [respond f]
  (let [requests (atom [])
        http (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (.createContext http "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [body (slurp (.getRequestBody exchange))
                              {:strs [id method params] :as message} (when (seq body) (json/read-str body))
                              call? (= "tools/call" method)
                              authorization (.getFirst (.getRequestHeaders exchange) "Authorization")
                              reply (cond
                                      call? {:jsonrpc "2.0" :id id :result (respond authorization)}
                                      message (server/respond message))
                              bytes (.getBytes (if reply (json/write-str reply) "") "UTF-8")]
                          (swap! requests conj (if call? (select-keys params ["name" "arguments"]) method))
                          (.set (.getResponseHeaders exchange) "Content-Type" "application/json")
                          (.sendResponseHeaders ^HttpExchange exchange (cond reply 200 message 202 :else 405)
                                                (if reply (alength bytes) -1))
                          (with-open [out (.getResponseBody exchange)] (.write out bytes))))))
    (.start http)
    (try (f (str "http://127.0.0.1:" (.getPort (.getAddress http)) "/mcp") requests)
         (finally (.stop http 0)))))

(defn- text [& blocks] {:content (for [block blocks] {:type "text" :text block})})

(defn- exa-search
  "Runs a search against a local stand-in for Exa that returns result."
  [result & args]
  (with-endpoint (constantly result)
    (fn [url _]
      (with-open [clients (mcp/open-session {::web/exa {:url url}})]
        (apply (get-in (web/operations {:web true :clients clients :approve (constantly true)})
                       ["web/search" :invoke])
               args)))))

(def ^:private exa-text
  (str "Note: No results matched the site restriction.\n\n"
       "Title: Clojure -  Transducers\nURL: https://clojure.org/reference/transducers\n"
       "Published: 2026-12-21T00:00:00.000Z\nAuthor: N/A\nHighlights:\n(whatever, input -> whatever)\n\n---\n\n"
       "Title: front matter\n---\nend \u202e\u0007😀"
       "\n\n---\n\nTitle: N/A\nURL: https://example.org/日本\nPublished: N/A\nAuthor: N/A\nText: plain"
       "\n\n---\n\nTitle: Again\nURL: https://clojure.org/reference/transducers\nPublished: N/A\nAuthor: N/A"
       "\n\n---\n\nTitle: Login\nURL: https://user:pass@example.org/\nPublished: N/A\nAuthor: N/A"
       "\n\n---\n\nTitle: Script\nURL: javascript:alert(1)\nPublished: N/A\nAuthor: N/A"
       "\n\n---\n\nTitle: Bare\nURL: http://example.org/a?q=1\nPublished: N/A\nAuthor: N/A"))

(deftest a-search-reaches-the-provider-only-after-approval-of-exactly-what-is-sent
  (with-endpoint (constantly (text exa-text))
    (fn [url requests]
      (with-open [clients (mcp/open-session {::web/exa {:url url}})]
        (let [asked (atom [])
              search (fn [answer & args]
                       (apply (get-in (web/operations {:web true :clients clients
                                                       :approve #(do (swap! asked conj %) answer)})
                                      ["web/search" :invoke])
                              args))]
          (doseq [args [[nil] [" \n"] [(apply str (repeat 1001 "a"))] ["q" 0] ["q" 9] ["q" 1.5] ["q" "2"]]]
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Expected" (apply search true args))))
          (is (empty? @asked))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"declined" (search false "é \"q\"\n\u202ex")))
          (is (empty? @requests))
          (search true "é \"q\"\n\u202ex" 2)
          (is (= [{:search "é \"q\" x" :provider "Exa" :limit 5}
                  {:search "é \"q\" x" :provider "Exa" :limit 2}]
                 @asked))
          (is (= [{"name" "web_search_exa"
                   "arguments" {"query" "é \"q\" x" "objective" "Find relevant sources" "numResults" 2}}]
                 (filter map? @requests))))))))

(deftest search-text-becomes-distinct-citable-sources
  (let [sources [{:title "Clojure - Transducers" :url "https://clojure.org/reference/transducers"
                  :snippet "(whatever, input -> whatever)\n\n---\n\nTitle: front matter\n---\nend 😀"}
                 {:title "https://example.org/%E6%97%A5%E6%9C%AC" :url "https://example.org/%E6%97%A5%E6%9C%AC"
                  :snippet "plain"}
                 {:title "Bare" :url "http://example.org/a?q=1" :snippet ""}]]
    (is (= sources (exa-search (text exa-text) "q")))
    (is (= (take 2 sources) (exa-search (text exa-text) "q" 2)))))

(deftest no-results-differ-from-failed-and-malformed-searches
  (doseq [result [(text "No search results found. Please try a different query.")
                  (text "Note: Relaxed.\n\nNo search results found. Please try a different query.")
                  (text "[]")
                  {:content [] :structuredContent {:results []}}]]
    (is (= [] (exa-search result "q"))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"^Exa search failed: Rate limit reached$"
                        (exa-search (assoc (text "Rate\u202e limit\nreached") :isError true) "q")))
  (doseq [result [{:content []} (text "") (text "Sorry") (text "[{") (text "{\"results\":5}") (text "[1]")
                  (text "[{\"title\":\"No address\"}]") (text "[]" "Sorry")]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"malformed" (exa-search result "q")) (pr-str result)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no usable"
                        (exa-search (text "[{\"url\":\"file:///etc/passwd\"}]") "q"))))

(deftest the-largest-result-reaches-the-worker-whole
  (let [rows (for [i (range 9)]
               {:title (apply str (repeat 500 "\"😀")) :snippet (apply str (repeat 9000 "\\😀\n"))
                :url (str "https://example.org/" i (apply str (repeat 1000 "a")))})]
    (with-endpoint (constantly {:content [] :structuredContent {:results rows}})
      (fn [url _]
        (with-open [clients (mcp/open-session {::web/exa {:url url}})
                    worker (repl/start "." {:operations (web/operations {:web true :clients clients
                                                                         :approve (constantly true)})})]
          (let [printed (repl/evaluate worker "(web/search \"q\" 8)")
                sources (edn/read-string printed)]
            (is (< (count printed) 15000))
            (is (= (map :url (take 8 rows)) (map :url sources)))
            (is (every? #(re-matches #"(?:\\😀\n)+(?:\\|\\😀)?…" (:snippet %)) sources))
            (is (every? #(re-matches #"(?:\"😀)+\"?…" (:title %)) sources))))))))

(deftest a-configured-tool-gets-only-the-query-and-cannot-return-its-credential
  (let [secret (System/getenv "HOME")
        row (fn [authorization] {:title "Found" :url "https://example.org/" :content (str "as " authorization)})
        run (fn [respond]
              (with-endpoint respond
                (fn [url requests]
                  (let [servers {:engine {:url url :token-env "HOME"}}
                        web {:search {:server :engine :tool "find" :arguments {:max 8 :query "mine"}}}
                        asked (atom [])]
                    (with-open [clients (mcp/open-session (web/servers web servers))]
                      (let [search (get-in (web/operations {:web web :mcp servers :clients clients
                                                            :approve #(swap! asked conj %)})
                                           ["web/search" :invoke])
                            result (try (search "q" 3) (catch clojure.lang.ExceptionInfo e (ex-message e)))]
                        (is (= [{:search "q" :provider "engine/find" :limit 3}] @asked))
                        (is (= [{"name" "find" "arguments" {"query" "q" "max" 8}}] (filter map? @requests)))
                        result))))))
        expected [{:title "Found" :url "https://example.org/" :snippet "as Bearer [redacted]"}]]
    (testing "structured"
      (is (= expected (run #(assoc (text "1 result") :structuredContent {:results [(row %)]})))))
    (testing "JSON text, which escapes the credential"
      (is (not (str/includes? (json/write-str secret) secret)))
      (is (= expected (run #(text (json/write-str {:results [(row %)]})))))
      (is (= expected (run #(let [body (json/write-str [(row %)])]
                              (assoc (text body) :structuredContent {:result body}))))))
    (testing "error"
      (is (= "engine/find search failed: bad Bearer [redacted]"
             (run #(assoc (text (str "bad " %)) :isError true)))))))

(deftest an-optional-search-header-is-redacted-even-in-encoded-result-text
  (let [web {:api-key-env "HOME"}
        servers (web/servers web nil)
        result (text (json/write-str [{:url "https://example.org/" :text (System/getenv "HOME")}]))]
    (with-endpoint (constantly result)
      (fn [url _]
        (with-open [clients (mcp/open-session (assoc-in servers [::web/exa :url] url))]
          (let [run (get-in (web/operations {:web web :clients clients :approve (constantly true)})
                            ["web/search" :invoke])]
            (is (= "[redacted]" (:snippet (first (run "query")))))))))
    (doseq [options [{:search false} {:search {:server :local :tool "search"}} {:api-key-env ""}]]
      (is (thrown? clojure.lang.ExceptionInfo (web/servers (merge web options) {:local {}}))))))

(deftest search-uses-only-the-server-that-the-configuration-selects
  (let [mcp {:engine {:command "/unavailable"}}]
    (doseq [web [nil false {:search false} {:search nil}]]
      (is (= mcp (web/servers web mcp)))
      (is (= {} (web/operations {:web web :mcp mcp}))))
    (doseq [web [true {} {:search true}]]
      (is (= (assoc mcp ::web/exa {:url "https://mcp.exa.ai/mcp"}) (web/servers web mcp))))
    (is (= mcp (web/servers {:search {:server :engine :tool "find"}} mcp)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"reserved" (web/servers true {::web/exa {:command "/x"}})))
    (doseq [web ["exa" {:search "exa"} {:search {:server :other :tool "find"}} {:search {:server :engine}}
                 {:search {:server :engine :tool "find" :arguments "max"}} {:search {:server :engine :tool " "}} {:search {:server "engine" :tool "find"}}]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Expected :web" (web/servers web mcp))))))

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
