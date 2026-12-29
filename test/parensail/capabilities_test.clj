(ns parensail.capabilities-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.capabilities :as capabilities]
            [parensail.protocol.mcp :as mcp]
            [parensail.repl.host :as repl]))

(deftest a-command-approval-does-not-grant-later-commands-in-the-same-cell
  (let [ops (capabilities/operations
             {:workspace "." :commands true
              :approve #(= ["/usr/bin/printf" "ok"] (:outside-sandbox %))})]
    (with-open [worker (repl/start "." {:operations ops})]
      (let [cell #(repl/text (repl/evaluate worker %))]
        (is (str/includes?
             (cell "(def first-result (:out (host/run \"/usr/bin/printf\" \"ok\"))) (host/run \"/bin/pwd\")")
             "declined"))
        (is (= "\"ok\"" (cell "first-result")))
        (is (= "nil" (cell "(get (ns-aliases *ns*) 'web)")))))))

(deftest unapproved-mcp-discovery-does-not-launch-a-server
  (let [ops (capabilities/operations {:mcp {:local {:command "/unavailable"}}
                                      :approve (constantly false)})]
    (with-open [worker (repl/start "." {:operations ops})]
      (is (= "[\"local\"]" (repl/evaluate worker "(mcp/servers)")))
      (is (str/includes? (repl/text (repl/evaluate worker "(mcp/tools :local)")) "declined"))
      (is (str/includes? (repl/text (repl/evaluate worker "(mcp/call :local \"write\" {})")) "declined")))))

(deftest an-mcp-server-cannot-echo-its-configured-credential-into-the-worker
  (let [servers {:local {:command (str (System/getProperty "java.home") "/bin/java")
                         :args ["-cp" (System/getProperty "java.class.path")
                                "clojure.main" "-m" "parensail.mcp.server"]
                         :env {"DEST" "HOME"}}}]
    (with-open [clients (mcp/open-session servers)
                worker (repl/start "." {:operations (capabilities/operations
                                                     {:mcp servers :clients clients :approve (constantly true)})})]
      (is (= "\"[redacted]\""
             (repl/evaluate worker "(get-in (mcp/call :local \"environment\" {}) [:structured-content :env :DEST])"))))))

(deftest a-wrong-argument-is-answered-with-the-usage-and-a-right-call
  (with-open [worker (repl/start "." {:operations (capabilities/operations {:workspace "." :web true :approve (constantly true)})})]
    (doseq [[code problem example] [["(project/run \"ls\" 5)" "string arguments" "(project/run \"git\" \"log\" \"-3\")"]
                                    ["(web/page 5)" "Expected a page URL" "(web/page \"https://example.org\")"]
                                    ["(web/read)" "Usage: (web/read url)" "(web/read \"https://example.org\")"]]
            :let [text (repl/text (repl/evaluate worker code))]]
      (is (str/includes? text problem))
      (is (str/includes? text (str "\nExample: " example))))))
