(ns parensail.options-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [parensail.options :as options]))

(defn- problem [& args] (try (options/parse args) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(deftest a-command-line-is-a-prompt-or-a-command-with-its-options
  (are [args expected] (= expected (options/parse args))
    [] {:command ""}
    ["Explain" "--this" "to" "me"] {:command "" :prompt "Explain --this to me"}
    ["status of the build"] {:command "" :prompt "status of the build"}
    ["--chat" "-C" "/work" "Fix" "it"] {:command "" :chat true :directory "/work" :prompt "Fix it"}
    ["resume"] {:command "resume" :resume :latest}
    ["resume" "--full"] {:command "resume" :resume :latest :full true}
    ["--full" "resume" "abc" "--chat" "Go" "on"] {:command "resume" :full true :chat true :resume "abc" :prompt "Go on"}
    ["eval" "--auto" "(+ 1 2)"] {:command "eval" :auto true :eval "(+ 1 2)"}
    ["eval" "--" "-1"] {:command "eval" :eval "-1"}
    ["--read" "a" "repl" "--read" "b"] {:command "repl" :read-paths ["a" "b"]}
    ["--no-mouse" "--persist" "8h" "Go"] {:command "" :mouse false :budget (java.time.Duration/ofHours 8) :prompt "Go"}
    ["--allow" "Bash(make *)" "--allow" "WebSearch" "Go"] {:command "" :allow ["Bash(make *)" "WebSearch"] :prompt "Go"}
    ["chats" "--saved"] {:command "chats" :saved true}
    ["-C" "/work" "chats" "--saved"] {:command "chats" :directory "/work" :saved true}
    ["chats" "--workspace" "/work"] {:command "chats" :directory "/work"}
    ["status" "--brief"] {:command "status" :brief true}
    ["status" "-C" "/work" "--brief"] {:command "status" :directory "/work" :brief true}
    ["--workspace" "/work" "status"] {:command "status" :directory "/work"}
    ["help" "web"] {:command "help" :topic "web"}
    ["eval" "--help"] {:command "eval" :help true :eval nil}))
(deftest an-error-names-the-option-and-what-to-use
  (are [expected args] (re-find expected (str (apply problem args)))
    #"no option --modle.*--model\?" ["--modle" "x"]
    #"no option --resume.*parensail resume\?" ["--resume" "abc"]
    #"no option --eval.*parensail eval\?" ["--eval" "1"]
    #"no option --zzzzzzzz.*help options" ["--zzzzzzzz"]
    #"argument for .*--model" ["--model"]
    #"argument for .*--model" ["--model" "--full" "Go"]
    #"--image does not go with eval" ["eval" "--image" "a.png" "1"]
    #"--ask and --yes contradict" ["--yes" "--ask" "Go"]
    #"quiet, compact or full" ["--trace" "loud"]
    #"put all of them in quotes" ["status" "of" "the" "build"]
    #"needs a form" ["eval"]))

(deftest the-help-fits-a-screen-and-each-command-has-its-own
  (is (<= (count (str/split-lines (options/help))) 32))
  (is (every? #(<= (count %) 100) (str/split-lines (options/help))))
  (doseq [{:keys [name text]} options/commands]
    (testing name
      (is (str/includes? (options/help) text))
      (is (str/starts-with? (options/help name) (str "Usage: parensail " name)))
      (is (str/includes? (options/help name) "--help"))))
  (is (str/includes? (options/help "eval") "--read-only"))
  (is (not (str/includes? (options/help "eval") "--image"))))
