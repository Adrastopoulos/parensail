(ns parensail.security.permissions-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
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

(deftest auto-mode-blocks-unapproved-remote-and-host-work-without-interrupting-the-session
  (let [policy (permissions/policy {:interactive? true :allowed-commands [["pwd"]]})
        prompt (fn [_] (throw (AssertionError. "Unexpected prompt")))
        authorize #(permissions/authorize! policy prompt %)]
    (permissions/change! policy :auto)
    (is (authorize {:cell "(+ 1 2)"}))
    (is (authorize {:outside-sandbox ["pwd"]}))
    (doseq [action [{:GET "https://example.org"} {:mcp :server :tool "update"}
                    {:agent "review" :model "m"} {:outside-sandbox ["pwd" "-L"]}]]
      (is (thrown-with-msg? Exception #"unattended" (authorize action))))
    (permissions/change! policy :workspace)
    (is (false? (permissions/authorize! policy (constantly false) {:GET "https://example.org"})))
    (is (thrown-with-msg? Exception #"read-only"
                          (permissions/change! (permissions/policy {:read-only? true}) :auto)))))

(deftest full-access-asks-only-about-a-push-that-is-not-routine-and-ends-on-reset
  (let [policy (permissions/policy {:interactive? true :full true})
        request #(permissions/authorize! policy (constantly false) %)
        host {:outside-sandbox ["/bin/sh" "-c" "true"]}]
    (doseq [action [host {:GET "https://example.org"} {:mcp :server :tool "update"} {:agent "review" :model "m"} {:search "x"}]]
      (is (true? (request action))))
    (is (false? (request {:push "main" :routine? false})))
    (permissions/change! policy :reset)
    (is (false? (request host)))
    ;; A flag for one run is stricter than the settings file.
    (doseq [stricter [{:ask true} {:read-only? true}]]
      (is (false? (permissions/authorize! (permissions/policy (assoc stricter :full true)) (constantly false) host))))
    (is (thrown? Exception (permissions/change! (permissions/policy {:read-only? true}) :full)))))

(deftest a-search-grant-does-not-grant-url-reads-mcp-or-host-commands
  (let [policy (permissions/policy {:auto true :allow-search true})
        request #(permissions/authorize! policy (constantly false) %)
        query {:search "JLine reader" :provider "Exa" :limit 5}]
    (is (true? (request query)))
    (doseq [action [{:GET "https://example.org"} {:mcp :search :tool "arbitrary"} {:outside-sandbox ["pwd"]}]]
      (is (thrown? clojure.lang.ExceptionInfo (request action))))
    (permissions/change! policy :reset)
    (is (thrown? clojure.lang.ExceptionInfo (request query)))
    (permissions/change! policy :workspace)
    (is (permissions/authorize! policy (constantly :session) query))
    (is (not (request (assoc query :search "different"))))
    (permissions/search! policy :off)
    (doseq [mode [:reset :ask]]
      (permissions/change! policy mode)
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"disabled" (request query))))
    (permissions/search! policy :ask)
    (is (false? (request query)))
    (is (thrown? clojure.lang.ExceptionInfo (permissions/search! (permissions/policy {:read-only? true}) :on)))))

(deftest a-wide-answer-covers-what-its-label-says-and-no-more
  (let [allowed (fn [first-action answer]
                  (let [policy (permissions/policy {:interactive? true})]
                    (is (true? (permissions/authorize! policy (constantly answer) first-action)))
                    #(permissions/authorize! policy (constantly false) %)))
        click {:mcp :browser :tool "click" :arguments {:x 1}}]
    (let [list-tools {:mcp :browser :request :list-tools}
          ok? (allowed list-tools :session)]
      (is (ok? list-tools))
      (is (not (ok? (assoc list-tools :mcp :mail))))
      (is (not (ok? click)))
      (is (not (ok? {:login "browser"}))))
    (let [ok? (allowed click :session)]
      (is (ok? (assoc click :arguments {:x 2})))
      (is (not (ok? {:mcp :browser :tool "type"})))
      (is (not (ok? {:mcp :mail :tool "click"}))))
    (let [ok? (allowed click :wide)]
      (is (ok? {:mcp :browser :tool "type"}))
      (is (ok? {:mcp :browser :request :list-tools}))
      (is (not (ok? {:mcp :mail :tool "type"}))))
    (let [ok? (allowed {:outside-sandbox ["gh" "pr" "create" "--title" "A"] :cwd "/w"} :wide)]
      (is (ok? {:outside-sandbox ["gh" "pr" "create" "--title" "B"] :cwd "/w"}))
      (is (not (ok? {:outside-sandbox ["gh" "pr" "merge" "1"] :cwd "/w"})))
      (is (not (ok? {:outside-sandbox ["gh"] :cwd "/w"}))))
    ;; The same for a program that nobody has heard of.
    (let [ok? (allowed {:outside-sandbox ["acme" "image" "--help"]} :wide)]
      (is (ok? {:outside-sandbox ["acme" "image" "--version"]}))
      (is (not (ok? {:outside-sandbox ["acme" "image" "delete" "--all"]}))))
    (let [ok? (allowed {:outside-sandbox ["acme" "image" "list"]} :wide)]
      (is (ok? {:outside-sandbox ["acme" "image" "list" "--long"]}))
      (is (not (ok? {:outside-sandbox ["acme" "image" "delete" "--all"]}))))
    (let [ok? (allowed {:GET "https://docs.example.org/a?q=1"} :wide)]
      (is (ok? {:GET "https://docs.example.org/b"}))
      (is (not (ok? {:GET "https://docs.example.org.evil.test/b"})))
      (is (not (ok? {:GET "http://docs.example.org/b"}))))
    ;; An answer that the request did not offer is not consent.
    (is (false? (permissions/authorize! (permissions/policy {:interactive? true}) (constantly :wide)
                                        {:outside-sandbox ["sh" "-c" "true"]})))))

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

(deftest programs-that-run-their-arguments-have-no-prefix
  (doseq [argv [["sh" "-c" "x"] ["python3" "run"] ["/tmp/tool" "run"] ["./tool" "run"] ["git" "push" "origin"] ["git" "-c" "a=b" "commit"]
                ["git" "config" "x"] ["gh" "api" "user"] ["acme" "auth" "token"] ["acme" "vault" "secrets"] ["npx" "tool"] ["curl" "x"] ["tool"]
                ;; The agent can write the scripts that these run.
                ["npm" "run" "build"] ["npm" "install"] ["cargo" "build"]]]
    (is (nil? (permissions/command-prefix argv)) (str argv)))
  (is (= [["git" "commit"] ["gh" "pr" "create"] ["wt-slot" "claim" "repo"]]
         (map permissions/command-prefix [["git" "commit" "-m" "x"] ["gh" "pr" "create"] ["wt-slot" "claim" "repo" "branch"]]))))

(deftest kept-approvals-return-in-a-later-session-of-the-same-project-only
  (let [root (.toFile (Files/createTempDirectory "kept" (make-array FileAttribute 0)))
        folder #(doto (io/file root %) .mkdirs)
        open (fn [dir answer] (session/open-session {:workspace (folder dir) :state-dir (str (folder "state")) :save? true :commands true
                                                     :interactive? true :event! identity :approve (constantly answer)}))
        run "(:exit (host/run \"/usr/bin/true\"))"
        try-run (fn [s] (try (session/evaluate! s run) (catch Exception e (ex-message e)) (finally ((:close! s)))))]
    (try
      (let [s (open "a" :session)]
        (session/evaluate! s run)
        (is (= 1 (session/keep-grants! s true)))
        ((:close! s)))
      (is (= "0" (try-run (open "a" false))))
      (is (re-find #"declined" (try-run (open "b" false))))
      (let [s (open "a" false)] (session/keep-grants! s false) ((:close! s)))
      (is (re-find #"declined" (try-run (open "a" false))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(def ^:private named {:web {:search {:server :engine :tool "find"}} :mcp {:engine {:command "/unavailable"}}})

(deftest only-writable-web-enabled-sessions-can-access-search-and-page-operations
  (doseq [[options expected] [[{:web false} #{}]
                              [(assoc named :read-only? true :allow-search true) #{}]
                              [{:web {:search false}} #{"web/read" "web/page"}]
                              [{:web true} #{"web/read" "web/page"}]
                              [named #{"web/read" "web/page" "web/search" "web/results"}]]]
    (let [s (session/open-session (assoc options :workspace "." :event! identity :auto true))]
      (try
        (is (= expected (set (filter #(re-find #"^web/" %) (keys (:operations s))))))
        (is (= (contains? expected "web/search") (:search? s)))
        (when (:search? s)
          (is (re-find #"unattended" (repl/text (session/evaluate! s "(web/search \"stay local\")")))))
        (finally ((:close! s)))))))

(deftest an-unattended-allowance-is-an-argument-vector-not-a-shell-prefix
  (let [argv ["/usr/bin/printf" "ok"]
        policy (permissions/policy {:yes true :allowed-commands [argv]})
        permitted? #(permissions/authorize! policy (constantly false) {:outside-sandbox %})]
    (is (permitted? argv))
    (is (not (permitted? (conj argv "extra"))))
    (is (not (permitted? ["/bin/sh" "-c" "/usr/bin/printf ok"])))
    (is (not (permissions/authorize! policy (constantly false) {:GET "https://example.org/"})))
    (permissions/change! policy :reset)
    (is (not (permitted? argv)))))
