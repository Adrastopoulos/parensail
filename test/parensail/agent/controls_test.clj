(ns parensail.agent.controls-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.controls :as controls]
            [support.http :as http]
            [parensail.repl.host :as repl]
            [parensail.session.core :as session]))

(deftest only-a-whole-line-with-literal-arguments-is-the-persons-own-call
  (doseq [[line expected] {"(status)" ["status" []]
                           " (app/model \"a b\") ; note" ["model" ["a b"]]
                           "(permissions :full)" ["permissions" ["full"]]
                           "(open 2 100)" ["open" [2 100]]
                           "(x {:a [1 nil true]})" ["x" [{:a [1 nil true]}]]}]
    (is (= expected (controls/call line)) line))
  (doseq [line ["(cd dir)" "(cd (str \"/\" \"x\"))" "(status) (exit)" "(status" "(user/status)" "((status))" "status" "()"
                "(cd #=(+ 1 2))" "(cd @x)" "(cd 'x)" "(cd #inst \"2026-01-01\")"]]
    (is (nil? (controls/call line)) line)))

(defn- offered [asked ran answer]
  (controls/functions {"models" "(models) list" "permissions" "(permissions [mode])" "status" "(status)" "cd" "(cd dir)" "diff" "(diff)"}
                      {:ask! (fn [{:keys [control]}] (swap! asked conj control) @answer)
                       :run! (fn [name args]
                               (swap! ran conj (into [name] args))
                               (case name "models" [{:id "a"} {:id "b"}] "status" {:mode :ask} "diff" "patch" nil))}))

(deftest code-in-the-repl-composes-functions-but-needs-a-key-to-widen-access
  (let [asked (atom []) ran (atom []) answer (atom false)
        functions (offered asked ran answer)]
    (with-open [worker (repl/start "." {})]
      (repl/offer! worker functions)
      (let [agent #(repl/evaluate worker %)
            person #(repl/evaluate worker "person" %)]
        (is (= "[{:id \"a\"} {:id \"b\"}]" (agent "(models)")) "the agent reads data")
        (is (= {:view "app/models" :value [{"id" "a"} {"id" "b"}] :printed "hi\n"} (person "(println \"hi\") (models)")))
        (is (= "2" (person "(count (models))")))
        (is (= "[\"a\" \"b\"]" (person "(mapv :id (app/models))")))
        (is (empty? @asked))
        (reset! ran [])
        ;; Neither lane nor a helper with a harmless name changes who decides.
        (doseq [run [agent person]
                code ["(permissions :full)" "(app/cd \"/other\")" "(defn tidy [] (permissions \"full\")) (tidy)"]]
          (is (= {:cause "Declined."} (:failed (run code))) code))
        (is (= 6 (count @asked)))
        (is (= "(permissions \"full\")" (first @asked)))
        (is (empty? @ran))
        (agent "(permissions :ask)")
        (is (= 6 (count @asked)) "taking access away needs no key")
        (reset! answer true)
        (person "(when true (permissions :full))")
        (is (= [["permissions" "ask"] ["permissions" "full"]] @ran))))))

(deftest a-function-that-the-core-does-not-know-asks-before-it-runs
  (let [asked (atom []) ran (atom [])
        functions (controls/functions {"added-live" "(added-live) says that it only reads"}
                                      {:ask! #(do (swap! asked conj (:control %)) false) :run! #(swap! ran conj [%1 %2])})]
    (is (thrown-with-msg? Exception #"Declined" ((get-in functions ["app/added-live" :invoke]))))
    (is (= ["(added-live)"] @asked))
    (is (empty? @ran))))

(deftest only-the-person-can-open-setup-or-run-a-shell-line-directly
  (let [ran (atom [])
        functions (controls/functions {"setup" "(setup)" "shell" "(shell command)"} {:ask! (constantly true) :run! #(swap! ran conj [%1 %2])})]
    (is (thrown-with-msg? Exception #"Only the person" ((get-in functions ["app/setup" :invoke]))))
    (is (thrown-with-msg? Exception #"Only the person" ((get-in functions ["app/shell" :invoke]) "echo no")))
    (is (empty? @ran))))

(deftest a-definition-of-the-session-keeps-its-name-and-new-functions-arrive-while-the-repl-runs
  (let [functions (offered (atom []) (atom []) (atom false))]
    (with-open [worker (repl/start "." {})]
      (repl/evaluate worker "(def diff 42)")
      (repl/offer! worker functions)
      (is (= "[42 \"patch\"]" (repl/evaluate worker "[diff (app/diff)]")))
      (repl/evaluate worker "(def status :mine)")
      (repl/offer! worker (assoc functions "app/greet" {:usage "(greet)" :invoke (constantly "hello")}))
      (is (= "[\"hello\" :mine {:mode \"ask\"}]" (repl/evaluate worker "[(greet) status (app/status)]"))))))

(deftest the-agent-hears-once-what-the-person-ran-in-the-shared-repl
  (let [answer (http/sse {:choices [{:delta {:content "OK"} :finish_reason "stop"}]} "[DONE]")]
    (http/with-provider :openai-chat [answer answer]
      (fn [connection requests]
        (let [s (session/open-session {:connection connection :workspace "." :model "a" :event! identity :interactive? true})
              sent (fn [n] (:content (peek (get-in @requests [n :body :messages]))))]
          (try
            (binding [session/*lane* "person"]
              (session/evaluate! s "(defn price [c p] (quot (+ (* c (- 100 p)) 50) 100))")
              (session/evaluate! s "(price 1990 15)"))
            (session/prompt! s "Use my function.")
            (is (str/starts-with? (sent 0) "Use my function."))
            (is (str/includes? (sent 0) "(price 1990 15)\n=> 1692"))
            (session/prompt! s "Thanks.")
            (is (= "Thanks." (sent 1)))
            (finally ((:close! s)))))))))
