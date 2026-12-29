(ns parensail.commands.work.changes-test
  (:require [clojure.test :refer [deftest is]]
            [parensail.commands.work.changes :as changes]
            [parensail.ui.interaction :as interaction]
            [parensail.ui.pager :as pager]
            [parensail.ui.terminal :as term])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- view [events]
  (let [terminal (LineDisciplineTerminal. "receipt" "xterm-256color" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
    (.setSize terminal (Size. 110 24))
    (with-open [ui (term/open terminal (constantly []) identity identity nil)]
      (let [{:keys [trace receipt event!]} (interaction/events ui false)]
        (term/begin! ui nil)
        (reset! trace "quiet")
        (run! event! events)
        ((:show changes/command) {:ui ui} ((:run changes/command) {:receipt receipt}))
        (pager/visible @(:inspector ui))))))

(defn- edit [path]
  {:type :edit :path path :line 1 :added 1 :removed 0})

(defn- finished [exit]
  [{:type :command :args ["check"]} {:type :exit :exit exit :out ""}])

(deftest repeated-edits-count-once-and-only-finished-commands-contribute-exits
  (let [{:keys [heading lines]} (view (concat [(edit "a") (edit "b") (edit "a")]
                                              (finished 0) (finished 2) (finished -1)
                                              [{:type :command :args ["running"]}]))]
    (is (re-find #"2 files.*3 commands.*2 nonzero" heading))
    (is (= 6 (count lines)))
    (is (not-any? #(re-find #"running" %) lines))))

(deftest a-file-and-a-failure-outside-the-retained-events-do-not-count-toward-the-view
  (let [{:keys [heading lines]} (view (concat [(edit "old")] (finished 1) (mapcat finished (repeat 40 0))))]
    (is (re-find #"40/42.*0 files.*40 commands.*0 nonzero" heading))
    (is (re-find #"^2 .*omitted" (first lines)))
    (is (not-any? #(re-find #"old|exit 1" %) lines))))
