(ns parensail.registry-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.builtins :as builtins]
            [parensail.commands :as commands]
            [parensail.ui.console :as console]))

(deftest injected-functions-are-isolated-and-control-their-own-validation-and-completion
  (let [suffix {:section "Inspection" :name "suffix" :help "Find by extension" :args "ext"
                :required? true
                :suggest (fn [{:keys [paths]} _] (mapv #(vector % nil) paths))
                :run (fn [{:keys [paths]} ext] (filterv #(str/ends-with? % ext) paths))}
        index (commands/registry (conj builtins/all suffix) false)
        ctx {:registry index :paths ["index.txt" "package.clj"]}]
    (is (= ["suffix"] (mapv first (commands/completions index "(suff" {}))))
    (is (= ["index.txt" "package.clj"] (mapv first (commands/completions index "(suffix " ctx))))
    (is (thrown-with-msg? Exception #"Usage: \(suffix ext\)" (commands/run! ctx "suffix" [])))
    (is (= ["package.clj"] (commands/run! ctx "suffix" [".clj"])))
    (is (empty? (commands/completions (commands/registry builtins/all false) "(suff" {})))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [suffix suffix] false)))
    (is (thrown? clojure.lang.ExceptionInfo (commands/registry [(assoc suffix :lane :unknown)] false)))))

(deftest functions-cannot-leak-across-modes-or-switch-busy-sessions
  (let [seen (atom []) direct (commands/registry builtins/all true)
        chat (commands/registry builtins/all false)
        call! @#'console/call!
        app {:registry chat :busy? true :switch! #(swap! seen conj %) :change-directory! #(swap! seen conj %)}]
    (doseq [[name & args] [["new-chat"] ["fork"] ["resume" "x"] ["allow-read" "/x"] ["reload"] ["cd" "/x"]]]
      (is (thrown-with-msg? Exception #"Session busy" (call! app name args)) name))
    (is (empty? @seen))
    (call! (assoc app :busy? false) "new-chat" [])
    (is (= [nil] @seen))
    (is (contains? direct "exit"))
    (is (not (contains? direct "model")))
    ;; Only a key answers a request. A call could come from changed code.
    (is (empty? (commands/completions chat "(allow " {})))))
