(ns parensail.platform.terminal-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]])
  (:import [java.io File]))

(defn- in-a-terminal
  "What a program shows in a terminal of its own."
  [& command]
  (:out (apply shell/sh "python3" "test/support/terminal.py" command)))

(defn- java [& arguments]
  (concat [(str (System/getProperty "java.home") "/bin/java") "--enable-native-access=ALL-UNNAMED"
           "-cp" (System/getProperty "java.class.path") "clojure.main"] arguments))

(def ^:private ask
  "What a program does that wants a password: it opens the terminal, whatever its input is."
  "if (: < /dev/tty) 2> /dev/null; then echo OPEN; else echo REFUSED; fi")

(deftest no-program-can-open-the-terminal-of-the-person-and-its-signals-still-arrive
  (let [shown (apply in-a-terminal
                     (java "-e"
                           (pr-str (list 'do '(require 'parensail.platform 'clojure.java.shell)
                                   ;; A hook and a library start programs without our code.
                                         (list 'defn 'ask [] (list :out (list 'clojure.java.shell/sh "/bin/sh" "-c" ask)))
                                         '(print "before" (ask))
                                         '(println "left" (parensail.platform/leave-terminal!) (parensail.platform/leave-terminal!))
                                         '(print "after" (ask))
                                         '(let [ended (promise)]
                                            (doseq [signal ["WINCH" "INT"]]
                                              (sun.misc.Signal/handle (sun.misc.Signal. signal)
                                                                      (reify sun.misc.SignalHandler
                                                                        (handle [_ _] (println "got" signal) (when (= "INT" signal) (deliver ended true))))))
                                            (println "READY")
                                            (println "ended" (deref ended 30000 false))
                                            (shutdown-agents))))))
        lines (map str/trim (str/split-lines shown))]
    (is (= ["before OPEN" "left true true" "after REFUSED" "READY" "got WINCH" "got INT" "ended true"]
           (remove str/blank? (map #(str/replace % "^C" "") lines)))
        shown)))

(deftest a-command-outside-the-sandbox-cannot-ask-in-the-terminal
  (let [settings (doto (File/createTempFile "settings" ".edn") (spit "{:commands true}"))
        shown (try (apply in-a-terminal
                          (java "-m" "parensail.main" "--config" (str settings) "--allow-command" (pr-str ["/bin/sh" "-c" ask])
                                "--eval" (pr-str (list :out (list 'host/run "/bin/sh" "-c" ask)))))
                   (finally (io/delete-file settings)))]
    (is (str/includes? shown "REFUSED") shown)
    (is (not (str/includes? shown "OPEN")) shown)))
