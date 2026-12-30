(ns parensail.ui.approval-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.ui.approval :as approval]
            [parensail.ui.pager :as pager]))

(deftest a-long-cell-is-readable-in-full-without-offering-a-reusable-grant
  (let [code (mapv #(str "(print " % ")") (range 21))
        panel (approval/panel {:cell (str/join "\n" code)})
        pages (iterate #(pager/move % :forward) (approval/layout panel 64 18))
        displayed (map #(approval/visible % 62) (take (count code) pages))]
    (is (= code (vec (distinct (rest (mapcat :lines displayed))))))
    (doseq [controls (map #(str/join "\n" (:controls %)) displayed)]
      (is (str/includes? controls "y   Yes"))
      (is (not (str/includes? controls "a   Yes"))))))

(deftest an-answer-names-in-full-what-it-allows-even-in-a-narrow-terminal
  (let [controls (fn [action width]
                   (:controls (-> (approval/panel action) (approval/layout (+ 2 width) 20) (approval/visible width))))
        command {:outside-sandbox ["gh" "pr" "create" "--title" "Fix"]}]
    (is (= ["› y   Yes"
            "  a   Yes, and don't ask again for this command in this session"
            "  p   Yes, and don't ask again for Bash(gh pr *) in this project"
            "  n   No"] (controls command 100)))
    (is (str/includes? (str/replace (str/join (controls command 30)) #"\s+" " ") "Bash(gh pr *)"))
    (is (str/includes? (nth (controls {:mcp :browser :tool "click" :arguments {:x 1}} 100) 1) "mcp__browser__click in this session"))
    (testing "where a rule asks, no answer lasts"
      (let [asked (with-meta command {:rule "Bash(gh *)"})]
        (is (= ["› y   Yes" "  n   No"] (controls asked 100)))
        (is (str/starts-with? (approval/question asked) "The rule Bash(gh *) asks."))))))

(deftest wrapped-command-arguments-preserve-spaces-and-punctuation
  (let [args ["/bin/echo" "  x  50%  --   a b  "]
        view (-> (approval/panel {:outside-sandbox args})
                 (approval/layout 29 18)
                 (approval/visible 27))]
    (is (str/includes? (apply str (:lines view)) "/bin/echo \"  x  50%  --   a b  \""))))

(deftest a-question-breaks-between-words-and-still-shows-every-character
  (let [text "Remove  the branch that nobody has used since the last release?"
        lines (:lines (-> (approval/panel {:widen text}) (approval/layout 24 18) (approval/visible 22)))
        shown (str/join lines)]
    (is (str/starts-with? shown text))
    (is (every? #(re-find #"[ ?]$" %) (take-while #(not (str/includes? % "Parensail")) lines)))))

(deftest a-manual-page-and-a-model-request-for-the-same-url-have-different-scope
  (let [url "https://example.org/offer?q=50%25"
        preview (fn [action]
                  (-> (approval/panel action)
                      (approval/layout 95 20)
                      (approval/visible 93)))
        manual (preview {:GET url :operator? true})
        model (preview {:GET url})]
    (is (str/includes? (first (:lines manual)) url))
    (is (= ["› y   Yes" "  n   No"] (:controls manual)))
    (is (str/includes? (str (:controls model)) "WebFetch(domain:example.org) in this project"))))

(deftest a-language-server-on-the-host-says-that-it-runs-the-project-build
  (let [text (:text (approval/panel {:outside-sandbox ["/bin/kotlin-lsp" "--stdio"] :cwd "/work" :language-server "Kotlin"}))]
    (is (str/includes? text "Run on host: /bin/kotlin-lsp --stdio"))
    (is (str/includes? text "runs this project's build with your account"))))
