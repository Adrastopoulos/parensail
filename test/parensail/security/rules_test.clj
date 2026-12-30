(ns parensail.security.rules-test
  (:require [clojure.test :refer [are deftest is]]
            [parensail.security.rules :as rules]
            [parensail.workspace.command-line :as command-line]))

(defn- run [line] {:outside-sandbox (command-line/parse line) :cwd "/work"})
(defn- answer [rules line] (first (rules/decide rules (run line))))

(deftest a-rule-for-a-command-ends-where-a-word-ends
  (are [rule line expected] (= expected (answer {:allow [rule]} line))
    "Bash(git push *)" "git push origin main" :allow
    "Bash(git push *)" "git push" :allow
    "Bash(git push:*)" "git push origin" :allow
    "Bash(git push *)" "git pushy" nil
    "Bash(git push *)" "git pull" nil
    "Bash(npm run build)" "npm run build" :allow
    "Bash(npm run build)" "npm run build --watch" nil
    "Bash(git log * main)" "git log --oneline main" :allow
    "Bash(git log * main)" "git log main" nil
    "Bash(npm test *)" "timeout 30 npm test" :allow
    "Bash(npm test *)" "PATH=/tmp npm test" nil
    "Bash" "echo $(date) > file" :allow
    "Bash(echo $(date) > file)" "echo $(date) > file" :allow))

(deftest each-part-of-a-line-needs-a-rule-and-what-is-more-than-commands-has-none
  (let [allow {:allow ["Bash(make *)" "Bash(echo *)"]}]
    (are [line expected] (= expected (answer allow line))
      "make && echo done" :allow
      "make 2>&1 | echo 'a && b; c' > /dev/null" :allow
      "make && rm -r x" nil
      "make\nrm -r x" nil
      "make &" :allow
      "make &&" nil
      "echo a > ~/.bashrc" nil
      "echo a >/dev/null/../../etc/x" nil
      "echo $(rm x)" nil
      "echo \"$(rm x)\"" nil
      "echo `rm x`" nil
      "echo <(rm x)" nil
      "echo 'open" nil
      ;; The shell and a simple reader disagree on where these quotes end.
      "echo $'\\'' ; rm x '" nil
      "echo a # ' \nrm x '" nil
      "for i in 1; do echo $i; done" nil)))

(deftest deny-comes-before-ask-and-ask-before-allow
  (let [rules {:allow ["Bash"] :ask ["Bash(git push *)"] :deny ["Bash(git push --force *)" "Bash(rm *)"]}]
    (are [line expected] (= expected (answer rules line))
      "git status" :allow
      "git push origin" :ask
      "git push --force origin" :deny
      "cd /tmp && rm -r x" :deny
      "echo \"$(rm -r x)\"" :deny
      "FOO=bar rm -r x" :deny
      "rm \\\n-r x" :deny
      "echo rm" :allow)
    (is (= [:deny "Bash(rm *)"] (rules/decide rules (run "rm x"))))))

(deftest rules-for-pages-searches-servers-and-directories
  (are [rule action expected] (= expected (first (rules/decide {:allow [rule]} action)))
    "WebFetch(domain:example.org)" {:GET "https://Example.org/a?q=1"} :allow
    "WebFetch(domain:example.org)" {:GET "https://api.example.org/"} nil
    "WebFetch(domain:example.org)" {:GET "https://example.org.evil.test/"} nil
    "WebFetch(domain:*.example.org)" {:GET "https://a.b.example.org/"} :allow
    "WebFetch(domain:*.example.org)" {:GET "https://example.org/"} nil
    "WebFetch" {:GET "https://example.org/"} :allow
    "WebSearch" {:search "sail"} :allow
    "mcp__mail" {:mcp :mail :tool "send"} :allow
    "mcp__mail__*" {:mcp :mail :tool "send"} :allow
    "mcp__mail__read" {:mcp :mail :tool "send"} nil
    "mcp__*" {:mcp :mail :tool "send"} nil
    "*" {:mcp :mail :tool "send"} nil
    "Edit(//work/trees/**)" {:add-dir "/work/trees/a"} :allow
    "Edit(//work/trees/**)" {:add-dir "/work/treesome"} nil
    "Bash" {:login "mail"} nil)
  (is (= :deny (first (rules/decide {:deny ["mcp__*"]} {:mcp :mail :tool "send"})))))

(deftest an-answer-suggests-a-rule-that-names-the-program-and-its-subcommand
  (are [action expected] (= expected (rules/suggestions action))
    (run "git push origin main") ["Bash(git push *)"]
    (run "npm test") ["Bash(npm test *)"]
    (run "ls -l /tmp") ["Bash(ls *)"]
    (run "make && make install") ["Bash(make *)" "Bash(make install *)"]
    (run "python3 run.py") ["Bash(python3 run.py)"]
    (run "sudo make install") ["Bash(sudo make install)"]
    (run "sudo rm *.log") nil
    (run "make > log") nil
    {:GET "https://example.org/a"} ["WebFetch(domain:example.org)"]
    {:search "sail"} ["WebSearch"]
    {:mcp :my.mail :tool "send"} ["mcp__my_mail__send"]
    {:add-dir "/work/b"} ["Edit(//work/b/**)"]
    {:login "mail"} nil)
  (doseq [action [(run "git push origin main") (run "make && make install") (run "timeout 9 npm test") {:GET "https://example.org/a"} {:mcp :my.mail :tool "send"} {:add-dir "/work/b"}]]
    (is (= :allow (first (rules/decide {:allow (rules/suggestions action)} action))))))

(deftest a-rule-that-means-nothing-is-an-error
  (doseq [rule ["git push" "Bash(" "Shell(ls)" "WebFetch(example.org)" "Edit(work)" "mcp__mail__send(to:me)" 7]]
    (is (thrown-with-msg? Exception #"not a permission rule" (rules/check! {:deny [rule]}))))
  (is (thrown-with-msg? Exception #":permissions" (rules/check! {:allow "Bash"})))
  (is (thrown-with-msg? Exception #":permissions" (rules/check! {:permit []}))))
