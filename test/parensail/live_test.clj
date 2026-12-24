(ns parensail.live-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.history :as history]
            [parensail.live :as live]
            [parensail.session :as session]
            [parensail.views :as views])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-folder [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "sail-image" (make-array FileAttribute 0))))
        folder (doto (io/file root "checkout") .mkdir)
        settings {:workspace (str folder) :state-dir (io/file root "state") :dev true :interactive? true
                  :reserved #{"/exit" "/allow"} :approve (constantly false) :event! identity}]
    (try (f settings)
         (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- define! [image target source arg expected]
  (live/apply-proposal! image (live/propose image target source [{:args [arg] :expect expected}])))

(deftest live-redefinition-changes-actual-application-output-without-replacing-the-main-repl
  (with-folder
    (fn [settings]
      (let [s (session/open-session settings) image (:live s)
            render #(live/render image #'views/token-summary {:input 5})]
        (try
          (is (= "5 input" (render)))
          (session/evaluate! s "(def still-here 41)")
          (is (str/includes? (session/evaluate! s
                                                "(self/redefine! 'parensail.views/token-summary \"(defn token-summary [usage] (str (:input usage) \\\"t\\\"))\" [{:args [{:input 4}] :expect \"4t\"}])")
                             ":applied"))
          (is (= "5t" (render)))
          (is (str/includes? (session/evaluate! s "(self/source 'parensail.views/token-summary)") "live"))
          (is (= "42" (session/evaluate! s "(inc still-here)")))
          (is (thrown-with-msg? Exception #"failed" (define! image "parensail.views/token-summary"
                                                      "(defn token-summary [_] \"bad\")" {:input 4} "4t")))
          (is (= "5t" (render)))
          (is (thrown-with-msg? Exception #"declined" (session/evaluate! s "(self/persist!)")))
          (is (not (.exists (:state-dir settings))))
          (session/evaluate! s "(self/rollback!)")
          (is (= "5 input" (render)))
          (finally ((:close! s))))))))

(deftest a-live-command-cannot-write-exfiltrate-host-state-or-replace-a-privileged-command
  (with-folder
    (fn [settings]
      (let [image (live/open settings (:reserved settings))
            blocked (io/file (:workspace settings) "attempt")]
        (try
          (doseq [target ["parensail.permissions/authorize!" "live/allow" "live/exit" "../oops"]]
            (is (thrown-with-msg? Exception #"editable" (define! image target "(defn allow [arg] arg)" "a" "a"))))
          (is (thrown? clojure.lang.ExceptionInfo (define! image "live/write" "(defn write [s] (spit \"attempt\" s) s)" "x" "x")))
          (is (not (.exists blocked)))
          (is (thrown? clojure.lang.ExceptionInfo (define! image "live/trick" "(defn trick [s] s) (def sneaky 1)" "x" "x")))
          (define! image "live/facts"
            "(defn facts [s] (str s (pr-str [(System/getenv \"PARENSAIL_API_KEY\") (resolve 'host/run) (resolve 'session/history)])))"
            "x" "x[nil nil nil]")
          (is (= "a[nil nil nil]" ((get-in (live/commands image) ["/facts" :run]) {:say identity} "a")))
          (finally (live/close! image)))))))

(deftest cancelling-a-live-command-keeps-every-definition
  (with-folder
    (fn [settings]
      (let [image (live/open settings (:reserved settings))]
        (try
          (define! image "live/slow" "(defn slow [s] (when (= s \"wait\") (Thread/sleep 1500)) s)" "a" "a")
          (define! image "live/echo" "(defn echo [s] s)" "b" "b")
          (let [started (promise) stopped (promise)
                caller (Thread/startVirtualThread
                        #(try (deliver started true)
                              (live/call! image "live/slow" ["wait"])
                              (catch InterruptedException _ (deliver stopped :interrupted))))]
            @started
            (Thread/sleep 300)
            (.interrupt caller)
            (is (= :interrupted (deref stopped 5000 :timeout))))
          (is (= ["live/slow" "live/echo"] (:active (live/status image))))
          (is (= "next" (live/call! image "live/slow" ["next"])))
          (finally (live/close! image)))))))

(deftest a-save-stores-only-what-the-person-reviewed-and-lets-them-try-it-first
  (with-folder
    (fn [settings]
      (let [image (live/open settings (:reserved settings))
            file #(io/file (history/storage-directory settings) "live.json")]
        (try
          (define! image "live/echo" "(defn echo [s] s)" "a" "a")
          (is (thrown-with-msg? Exception #"changed before the save"
                                (live/persist! image (fn [_] @(future (define! image "live/late" "(defn late [s] s)" "a" "a"))))))
          (is (not (.exists (file))))
          (is (:saved (live/persist! image #(is (= "tried" (deref (future (live/call! image "live/echo" ["tried"])) 5000 %))))))
          (is (.exists (file)))
          (finally (live/close! image)))))))

(deftest a-save-in-another-process-is-reported-and-does-not-derail-the-next-cell
  (with-folder
    (fn [settings]
      (let [s (session/open-session (assoc settings :approve (constantly true)))
            lock (str (io/file (history/storage-directory! settings) "live.lock"))
            code (pr-str (list 'let ['c (list 'java.nio.channels.FileChannel/open (list 'java.nio.file.Path/of lock '(make-array String 0))
                                              '#{java.nio.file.StandardOpenOption/CREATE java.nio.file.StandardOpenOption/WRITE}
                                              '(make-array java.nio.file.attribute.FileAttribute 0))]
                               '(.lock c) '(println "held") '(read-line)))
            holder (.start (ProcessBuilder. ^java.util.List [(str (System/getProperty "java.home") "/bin/java")
                                                             "-cp" (System/getProperty "java.class.path") "clojure.main" "-e" code]))]
        (try
          (is (= "held" (.readLine (io/reader (.getInputStream holder)))))
          (define! (:live s) "live/echo" "(defn echo [s] s)" "a" "a")
          (is (str/includes? (session/evaluate! s "(self/persist!)") "Another session is saving"))
          (is (= "3" (session/evaluate! s "(+ 1 2)")))
          (finally (.destroyForcibly holder) (.waitFor holder) ((:close! s))))))))

(deftest saved-definitions-are-opt-in-and-do-not-clobber-another-session
  (with-folder
    (fn [settings]
      (let [open #(live/open settings (:reserved settings))
            first (open) stale (open)]
        (try
          (define! first "live/trim" "(defn trim [s] (str/trim s))" " x" "x")
          (is (:saved (live/persist! first nil)))
          (define! stale "live/echo" "(defn echo [s] s)" "hi" "hi")
          (is (thrown-with-msg? Exception #"Another session" (live/persist! stale nil)))
          (finally (live/close! first) (live/close! stale)))
        (let [old (session/open-session (dissoc settings :dev))
              loaded (open)]
          (try
            (is (not (contains? (:operations old) "self/redefine!")))
            (is (= "result" (live/call! loaded "live/trim" [" result "])))
            (is (= 1 (:passed (live/verify! loaded))))
            (is (empty? (:active (live/restore! loaded false))))
            (finally ((:close! old)) (live/close! loaded))))
        (let [file (io/file (history/storage-directory settings) "live.json")]
          (spit file "truncated")
          (let [broken (open)]
            (try (is (string? (:error (live/status broken))))
                 (is (empty? (live/commands broken)))
                 (is (= "truncated" (slurp file)))
                 (finally (live/close! broken)))))))))
