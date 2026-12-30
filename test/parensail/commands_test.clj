(ns parensail.commands-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.ui.console :as console]
            [parensail.ui.mention :as mention]
            [parensail.session.sessions :as sessions]))

(def ^:private chat (commands/registry builtins/all false))
(def ^:private direct (commands/registry builtins/all true))

(defn- closed [rows] (map (comp :closed peek) rows))

(deftest overview-and-menu-cover-the-same-functions
  (doseq [registry [direct chat]]
    (let [overview (str/split-lines (commands/help registry))
          menu (commands/completions registry "/" {})]
      (is (<= (count overview) 8))
      (is (= (set (map (comp #(str "/" %) first) menu)) (set (mapcat #(rest (str/split % #"\s+")) overview))))
      (is (every? (complement str/blank?) (map second menu))))))

(deftest no-function-hides-one-of-clojure
  (doseq [name (keys chat)]
    (is (nil? (ns-resolve 'clojure.core (symbol name))) name)))

(deftest completion-matches-prefixes-but-help-matches-exact-names
  (let [choices (into {} (map (juxt first second)) (commands/completions chat "/model" {}))
        detail (commands/help chat "model")]
    (is (= #{"model" "models"} (set (keys choices))))
    (is (str/includes? detail "/model [ID]"))
    (is (str/includes? detail (choices "model")))
    (is (not (str/includes? detail "models")))
    (is (thrown-with-msg? Exception #"no command" (commands/help chat "mod")))))

(deftest a-suggestion-is-a-complete-command-and-other-lines-get-none
  (let [rows #(commands/completions chat % {:models (constantly ["ab" "a" "b c"]) :model "ab"})]
    (is (= ["/model ab" "/model a" "/model \"b c\""] (closed (rows "/model ")) (closed (rows "/model \""))))
    (is (= ["/model a" "/model ab"] (closed (rows "/model a"))) "what is typed in full comes first")
    (is (= ["/effort high"] (closed (rows "/effort hi"))))
    (doseq [line ["/model \"a\"" "(model " "/model\n" "/usr/bin" "model" "say /model" "/effort :hi"]]
      (is (empty? (rows line)) line))))

(deftest effort-offers-and-accepts-only-what-the-model-accepts
  (let [state (atom {:model "m" :effort "low"})
        efforts {"m" ["low" "max"]}
        set-to #((get-in chat ["effort" :run]) {:session {:state state} :bench {:efforts efforts}} %)]
    (is (= ["/effort default" "/effort low" "/effort max"]
           (closed (commands/completions chat "/effort " {:efforts #(efforts "m")}))))
    (with-redefs [client/call! (fn [_ effort] (swap! state assoc :effort effort))]
      (is (= ["max" "default" "low"] (vec (repeatedly 3 #(set-to "cycle")))))
      (is (thrown-with-msg? Exception #"m accepts these effort levels: default, low, max" (set-to "xhigh")))
      (is (thrown-with-msg? Exception #"/persist 8h GOAL" (set-to "persistent")))
      (is (= "low" (:effort @state)))
      (swap! state assoc :model "unlisted")
      (is (= "xhigh" (set-to "xhigh"))))))

(deftest direct-repl-excludes-chat-functions-and-arguments
  (is (seq (commands/completions direct "/sta" {})))
  (is (thrown-with-msg? Exception #"no command" (commands/help direct "model")))
  (doseq [prefix ["/mod" "/model " "/resume "]]
    (is (empty? (commands/completions direct prefix {})))))

(deftest the-start-of-a-line-tells-what-it-is
  (is (= [:form "(+ 1 2)"] (commands/parse "  (+ 1 2) ")))
  (doseq [input ["exit" "quit"]] (is (= [:command "/quit"] (commands/parse input))))
  (doseq [input ["/model" "/model a/b" "/nothing" "/btw one\ntwo"]] (is (= [:command input] (commands/parse (str " " input " ")))))
  (is (= [:shell "git log | head"] (commands/parse " !git log | head ")))
  (doseq [input ["fix it (now)" "[1 2]" "'(1 2)" "exit code" "stop!" "/Users/me/notes.txt says what?" "/usr/bin/x" "// a comment" "say /model"]]
    (is (= [:message input] (commands/parse input)))))

(deftest words-of-a-command-line-become-its-arguments
  (doseq [[line expected] {"/status" ["status" []]
                           "/model  gpt-5 " ["model" ["gpt-5"]]
                           "/effort high" ["effort" ["high"]]
                           "/open 2 100" ["open" [2 100]]
                           "/recall \"two words\" 40" ["recall" ["two words" 40]]
                           "/recall \"40\"" ["recall" ["40"]]
                           "/recall \"say \\\"hi\\\"\"" ["recall" ["say \"hi\""]]
                           "/stop-job 1234" ["stop-job" ["1234"]]
                           "/permissions allow Bash(npm test *)" ["permissions" ["allow" "Bash(npm test *)"]]
                           "/permissions allow \"Bash(npm test *)\"" ["permissions" ["allow" "Bash(npm test *)"]]
                           "/persist 8h Make \"all\" tests\npass" ["persist" ["8h" "Make \"all\" tests\npass"]]
                           "/btw what's \"x\"  for?" ["btw" ["what's \"x\"  for?"]]
                           "/cd two words/" ["cd" ["two words/"]]
                           "/recall \"two words" ["recall" ["two words"]]}]
    (is (= expected (commands/call chat (second (commands/parse line)))) line))
  (doseq [text ["say \"done\"" "\"quoted\"" "\"a\" or \\ b\nand more" "/not a command"]]
    (is (= ["queue" [text]] (commands/call chat (commands/line "queue" text))) "a message comes back as it was")))

(deftest an-unknown-command-names-the-nearest-one
  (is (thrown-with-msg? Exception #"no command /modle\. Do you mean /model\?" (commands/call chat "/modle x")))
  (is (thrown-with-msg? Exception #"Do you mean /quit\?" (commands/call chat "/exit")))
  (is (thrown-with-msg? Exception #"no command /frobnicate\. /help" (commands/call chat "/frobnicate"))))

(deftest resume-filters-the-entire-workspace-catalog
  (let [older {:id "abcdef01-1234-5678-9012-345678901234" :updated-at 1000
               :title "Fix Invoice Rounding [v2].*" :interrupted? true}
        newer (assoc older :id "abcdef01-9999-5678-9012-345678901234"
                     :title "Invoice rounding follow-up" :interrupted? false)
        items (concat (for [n (range 25)]
                        {:id (format "%08d-1234-5678-9012-345678901234" n)
                         :updated-at 3000 :title "Something else"})
                      [newer older])
        options {:recent (constantly items)}
        matches #(commands/completions chat (str "/resume " %) options)]
    (is (= 27 (count (matches ""))))
    (is (= (map :id [newer older]) (map first (matches "  INVOICE rounding  ")) (map first (matches "\"INVOICE rounding"))))
    (is (= (map :id [newer older]) (map first (matches "ABcdEF01"))))
    (is (= [(:id older)] (map first (matches "ABCDEF01-12"))))
    (is (= [(:id older)] (map first (matches "\"[v2].*"))))
    (is (empty? (matches "invoice.*rounding")))
    (is (empty? (matches "bcdef01")))
    (is (= (sessions/listing [older]) (str "abcdef01  " (second (first (matches "\"[v2]"))))))
    (is (str/includes? (second (last (matches "invoice"))) "[interrupted] Fix Invoice Rounding"))
    (is (not (str/includes? (second (first (matches "invoice"))) "[interrupted]")))
    (is (empty? (commands/completions direct "/resume invoice" options)))
    (is (empty? (commands/completions chat "/resume invoice" {:recent (constantly nil)})))
    (is (empty? (commands/completions chat "/resume invoice" {})))))

(deftest trailing-file-mentions
  (is (= {:start 0 :query "src"} (mention/active "@src")))
  (is (= {:start 3 :query "src/a b"} (mention/active "🔎\n@\"src/a b")))
  (let [path "a \"quote\" and \\backslash"]
    (is (= {:start 0 :query path} (mention/active (str "@" (apply str (butlast (pr-str path))))))))
  (doseq [line ["x@y" "hello a@b.com" "(resume @src" "  (deref @src" "@a now" "@a " "@\"a b\"" "@\"a b\" next"]]
    (is (nil? (mention/active line)))))

(deftest file-ranking-precedes-the-menu-limit
  (let [paths (concat (for [i (range 150)] (str i "/a[1]x")) ["[1]/readme" "dir/[1]" "[1]"])
        options (commands/completions chat "read @[1]" {:files (constantly paths)})]
    (is (= 100 (count options)))
    (is (= ["@[1]" "@dir/[1]" "@[1]/readme"] (mapv first (take 3 options))))))

(deftest injected-functions-are-isolated-and-control-their-own-validation-and-completion
  (let [suffix {:section "Inspection" :name "suffix" :help "Find by extension" :args "EXT"
                :required? true
                :suggest (fn [{:keys [paths]} _] (mapv #(vector % nil) paths))
                :run (fn [{:keys [paths]} ext] (filterv #(str/ends-with? % ext) paths))}
        index (commands/registry (conj builtins/all suffix) false)
        ctx {:registry index :paths ["index.txt" "package.clj"]}]
    (is (= ["suffix"] (mapv first (commands/completions index "/suff" {}))))
    (is (= ["index.txt" "package.clj"] (mapv first (commands/completions index "/suffix " ctx))))
    (is (thrown-with-msg? Exception #"Usage: /suffix EXT" (commands/run! ctx "suffix" [])))
    (is (= ["package.clj"] (commands/run! ctx "suffix" [".clj"])))
    (is (empty? (commands/completions (commands/registry builtins/all false) "/suff" {})))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [suffix suffix] false)))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [(assoc suffix :lane :unknown)] false)))))

(deftest functions-cannot-leak-across-modes-or-switch-busy-sessions
  (let [seen (atom []) direct (commands/registry builtins/all true)
        chat (commands/registry builtins/all false)
        call! @#'console/call!
        app {:registry chat :busy? true :switch! #(swap! seen conj %) :change-directory! #(swap! seen conj %)}]
    (doseq [[name & args] [["new"] ["fork"] ["resume" "x"] ["allow-read" "/x"] ["reload"] ["cd" "/x"]]]
      (is (thrown-with-msg? Exception #"Session busy" (call! app name args)) name))
    (is (empty? @seen))
    (call! (assoc app :busy? false) "new" [])
    (is (= [nil] @seen))
    (is (contains? direct "quit"))
    (is (not (contains? direct "model")))
    ;; Only a key answers a request. A call could come from changed code.
    (is (empty? (commands/completions chat "/allow " {})))))
