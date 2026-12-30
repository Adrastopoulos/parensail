(ns parensail.security.permissions-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [parensail.security.permissions :as permissions]
            [parensail.repl.host :as repl]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest a-session-grant-authorizes-only-the-approved-command-until-revoked
  (let [workspace (.toFile (Files/createTempDirectory "grants" (make-array FileAttribute 0)))
        answers (atom [:session false false])
        settings {:workspace workspace :commands true :interactive? true :event! identity
                  :approve (fn [_] (ffirst (swap-vals! answers rest)))}
        s (session/open-session settings)
        cmd "(host/run \"/bin/sh\" \"-c\" \"printf X >> output\")"
        file (io/file workspace "output")]
    (try
      (session/evaluate! s cmd)
      (session/evaluate! s cmd)
      (is (= "XX" (slurp file)))
      (is (thrown-with-msg? Exception #"declined" (session/evaluate! s "(host/run \"/bin/rm\" \"output\")")))
      (permissions/change! (:policy s) :reset)
      (is (thrown-with-msg? Exception #"declined" (session/evaluate! s cmd)))
      (is (= "XX" (slurp file)))
      (finally
        ((:close! s))
        (io/delete-file file true)
        (io/delete-file workspace)))))

(defn- asks
  "A function that tells whether an action runs without a question, for a policy."
  [policy]
  #(permissions/authorize! policy (constantly false) %))

(def ^:private command {:outside-sandbox ["git" "push" "origin"] :cwd "/work"})

(deftest auto-mode-blocks-what-no-rule-allows-without-asking
  (let [policy (permissions/policy {:interactive? true :permissions {:allow ["Bash(git push *)"] :ask ["WebSearch"]}})
        authorize #(permissions/authorize! policy (fn [_] (throw (AssertionError. "Unexpected prompt"))) %)]
    (permissions/change! policy :auto)
    (is (authorize {:cell "(+ 1 2)"}))
    (is (authorize command))
    (doseq [action [{:GET "https://example.org"} {:mcp :server :tool "update"} {:search "x"} {:outside-sandbox ["git" "pull"]}]]
      (is (thrown-with-msg? Exception #"unattended" (authorize action))))
    (is (thrown-with-msg? Exception #"read-only" (permissions/change! (permissions/policy {:read-only? true}) :auto)))))

(deftest full-access-asks-only-where-a-rule-says-so-and-ends-on-reset
  (let [policy (permissions/policy {:interactive? true :full true :permissions {:ask ["Bash(git push *)"] :deny ["Bash(rm *)"]}})
        host {:outside-sandbox ["/bin/sh" "-c" "true"]}]
    (doseq [action [host {:GET "https://example.org"} {:mcp :server :tool "update"} {:search "x"}]]
      (is (true? ((asks policy) action))))
    (is (false? ((asks policy) command)))
    (is (thrown-with-msg? Exception #"rule Bash\(rm \*\) denies" ((asks policy) {:outside-sandbox ["rm" "x"]})))
    (permissions/change! policy :reset)
    (is (false? ((asks policy) host)))
    ;; A flag for one run is stricter than the settings file.
    (doseq [stricter [{:ask true} {:read-only? true}]]
      (is (false? ((asks (permissions/policy (assoc stricter :full true))) host))))
    (is (thrown? Exception (permissions/change! (permissions/policy {:read-only? true}) :full)))))

(deftest an-answer-covers-what-it-names-and-only-the-project-keeps-it
  (let [answered (fn [action answer]
                   (let [policy (permissions/policy {:interactive? true})]
                     (is (true? (permissions/authorize! policy (constantly answer) action)))
                     [policy (asks policy)]))
        other {:outside-sandbox ["git" "push" "backup"] :cwd "/work"}
        click {:mcp :browser :tool "click" :arguments {:x 1}}]
    (let [[_ ok?] (answered command :session)]
      (is (= [true false] (map ok? [command other]))))
    (let [[policy ok?] (answered command :project)]
      (is (= [true true false] (map ok? [command other {:outside-sandbox ["git" "pull"]}])))
      (is (= {:allow ["Bash(git push *)"]} (permissions/rules-of @policy)))
      (permissions/change! policy :reset)
      (is (ok? other)))
    (let [[policy ok?] (answered click :session)]
      (is (= [true false false] (map ok? [(assoc click :arguments {:x 2}) (assoc click :tool "type") {:login "browser"}])))
      (permissions/change! policy :reset)
      (is (not (ok? click))))
    (testing "an answer that the request did not offer is not consent"
      (doseq [action [{:outside-sandbox ["/bin/sh" "-c" "ls > x"]} {:login "mail"} (with-meta command {:unsaved? true})]]
        (is (false? (permissions/authorize! (permissions/policy {:interactive? true}) (constantly :project) action)))))
    (testing "where a rule asks, each time has its own answer"
      (let [policy (permissions/policy {:interactive? true :permissions {:ask ["Bash(git push *)"]}})]
        (is (false? (permissions/authorize! policy (constantly :session) command)))
        (is (true? (permissions/authorize! policy (constantly true) command)))))))

(deftest the-trust-of-a-server-is-a-rule
  (let [ok? (asks (permissions/policy {:interactive? true :mcp {:mail {:trust true} :notes {:trust ["read"]} :web {}}}))]
    (is (= [true true false false] (map ok? [{:mcp :mail :tool "send"} {:mcp :notes :tool "read"} {:mcp :notes :tool "write"} {:mcp :web :tool "x"}])))))

(deftest a-url-that-the-person-wrote-can-only-be-read-as-written-or-shortened
  (let [texts ["What is this? https://eip.example.com/eip/start.do;jsessionid=3F0A.app1 (see also http://a.example/x?q=1)." nil]
        typed? (partial permissions/typed-url? texts)]
    (doseq [url ["https://eip.example.com/eip/start.do;jsessionid=3F0A.app1" "https://eip.example.com/eip/start.do"
                 "https://eip.example.com/eip/" "https://eip.example.com/eip" "https://eip.example.com" "http://a.example/x?q=1" "http://a.example/x"]]
      (is (typed? url) url))
    (doseq [url ["https://eip.example.com/eip/start" "https://eip.example.com/other" "https://eip.example.com/eip/start.do?leak=secret"
                 "https://eip.example.com/eip/start.do;jsessionid=secret" "http://eip.example.com/eip/start.do" "https://eip.example.co"
                 "https://b.example/" "http://a.example/x?q=2" "http://a.example/x?q=1&s=secret"]]
      (is (not (typed? url)) url))))

(deftest saved-rules-return-in-a-later-session-of-the-same-project-only
  (let [root (.toFile (Files/createTempDirectory "saved" (make-array FileAttribute 0)))
        folder #(doto (io/file root %) .mkdirs)
        open (fn [dir answer] (session/open-session {:workspace (folder dir) :state-dir (str (folder "state")) :save? true :commands true
                                                     :interactive? true :event! identity :approve (constantly answer)}))
        try-run (fn [s] (try (session/evaluate! s "(:exit (host/run \"/usr/bin/true\"))") (catch Exception e (ex-message e)) (finally ((:close! s)))))
        change! (fn [kind rule] (let [s (open "a" false)] (try (session/change-rule! s kind rule) (finally ((:close! s))))))]
    (try
      (is (= "0" (try-run (open "a" :project))))
      (is (= "0" (try-run (open "a" false))))
      (is (re-find #"declined" (try-run (open "b" false))))
      (change! :deny "Bash(/usr/bin/true *)")
      (is (re-find #"denies" (str (try-run (open "a" true)))))
      (change! nil "Bash(/usr/bin/true *)")
      (is (re-find #"declined" (try-run (open "a" false))))
      (is (thrown-with-msg? Exception #"not a permission rule" (change! :allow "git push")))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(def ^:private named {:web {:search {:server :engine :tool "find"}} :mcp {:engine {:command "/unavailable"}}})

(deftest only-writable-web-enabled-sessions-can-access-search-and-page-operations
  (doseq [[options expected] [[{:web false} #{}]
                              [(assoc named :read-only? true :allow ["WebSearch"]) #{}]
                              [{:web {:search false}} #{"web/read" "web/page"}]
                              [{:web true} #{"web/read" "web/page"}]
                              [named #{"web/read" "web/page" "web/search" "web/results"}]]]
    (let [s (session/open-session (assoc options :workspace "." :event! identity :auto true))]
      (try
        (is (= expected (set (filter #(re-find #"^web/" %) (keys (:operations s))))))
        (when (contains? expected "web/search")
          (is (re-find #"unattended" (repl/text (session/evaluate! s "(web/search \"stay local\")")))))
        (finally ((:close! s)))))))
