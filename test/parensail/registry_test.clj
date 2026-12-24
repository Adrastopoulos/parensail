(ns parensail.registry-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]))

(deftest injected-commands-are-isolated-and-control-their-own-validation-and-completion
  (let [suffix {:section "Inspection" :name "/suffix" :help "Find by extension" :args "EXT"
                :required? true
                :suggest (fn [{:keys [paths]} _] (mapv #(vector % nil) paths))
                :run (fn [{:keys [paths]} ext] (filterv #(str/ends-with? % ext) paths))}
        index (commands/registry (conj builtins/all suffix) false)
        ctx {:registry index :say identity :paths ["index.txt" "package.clj"]}]
    (is (= ["/suffix"] (mapv first (commands/completions index "/suff" {}))))
    (is (= ["index.txt" "package.clj"] (mapv first (commands/completions index "/suffix " ctx))))
    (is (= (commands/help index "suffix") (commands/dispatch! ctx "/suffix" nil)))
    (is (= ["package.clj"] (commands/dispatch! ctx "/suffix" ".clj")))
    (is (empty? (commands/completions (commands/registry builtins/all false) "/suff" {})))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [suffix suffix] false)))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [(assoc suffix :lane :unknown)] false)))))

(deftest commands-cannot-leak-across-modes-or-switch-busy-sessions
  (let [seen (atom []) direct (commands/registry builtins/all true)
        chat (commands/registry builtins/all false)
        app {:registry chat :busy? true :say identity :switch! #(swap! seen conj %)}]
    (doseq [name ["/new" "/fork" "/resume" "/read" "/reload" "/cd"]]
      (commands/dispatch! app name "session"))
    (is (empty? @seen))
    (commands/dispatch! (assoc app :busy? false) "/new" nil)
    (is (= [nil] @seen))
    (is (= :exit (commands/dispatch! {:registry direct} "/exit" nil)))
    (is (empty? (commands/completions direct "/search" {})))
    (is (empty? (commands/completions chat "/allow" {})))
    (is (= [["100a" nil]] (commands/completions chat "/allow " {:pending "100a"})))
    (is (empty? (commands/completions chat "/allow " {})))))
