(ns parensail.ui.mention-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history]
            [parensail.ui.mention :as mention]
            [parensail.provider.http :as http]
            [parensail.session.core :as session])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-project [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "mention" (make-array FileAttribute 0))))
        repo (doto (io/file root "work") .mkdir)]
    (try (f repo root)
         (finally
           (with-open [paths (Files/walk (.toPath root) (make-array java.nio.file.FileVisitOption 0))]
             (run! #(Files/delete ^java.nio.file.Path %) (reverse (iterator-seq (.iterator paths)))))))))

(deftest only-exact-explicit-files-are-attached-without-following-links
  (with-project
    (fn [repo root]
      (let [show #(mention/previews repo % identity)
            outside (io/file root "outside")
            src (doto (io/file repo "src") .mkdir)
            file (io/file src "name with @.txt")]
        (spit outside "outside the project")
        (spit file "chosen")
        (spit (io/file src "a") "line one\nline two")
        (doseq [p [".env" "auth.json" "key.pem" "credentials.json" "id_rsa" "x@y" "visible"]]
          (spit (io/file repo p) "not selected"))
        (spit (io/file repo "broken") (str "x" (char 0) "y"))
        (doseq [[link to] [["link" outside] ["alias" src]]]
          (Files/createSymbolicLink (.toPath (io/file repo link)) (.toPath to) (make-array FileAttribute 0)))
        (let [preview (show "Compare @src/a, @\"src/name with @.txt\" and @./src/a.")]
          (is (str/includes? preview "1: chosen"))
          (is (= 1 (count (re-seq #"2: line two" preview)))))
        (is (str/includes? (show "See @x@y") "not selected"))
        (doseq [prompt ["Read visible and src/a" "a@visible" "`@visible`" "```\n@visible\n```"
                        "@broken" "@vis" "@src" "@.env" "@auth.json" "@key.pem" "@credentials.json" "@id_rsa"
                        "@link" "@alias/a" "@../outside" "@src/../../outside" "@src/a:extra" "@src/a\\suffix"
                        (str "@" outside) "@\"visible\"and"]]
          (is (nil? (show prompt)) prompt))))))

(deftest numbered-previews-preserve-real-blank-lines-but-not-a-phantom-line-at-eof
  (with-project
    (fn [repo _]
      (spit (io/file repo "sample") "first\r\n\r\nthird\rfourth\n")
      (is (str/ends-with? (mention/previews repo "@sample" identity) "1: first\n2: \n3: third\n4: fourth")))))

(deftest a-preview-stops-at-whole-characters-and-finite-line-and-file-limits
  (with-project
    (fn [repo _]
      (spit (io/file repo "length") (str (.repeat "a" 4095) "界MORE"))
      (spit (io/file repo "lines") (str (.repeat "row\n" 100) "omitted"))
      (doseq [name ["c" "d" "e"]] (spit (io/file repo name) (str "choice-" name)))
      (let [result (mention/previews repo "@length @lines @c @d @e" identity)]
        (is (str/includes? result (.repeat "a" 4095)))
        (is (str/includes? result "100: row"))
        (is (str/includes? result "choice-d"))
        (is (not (re-find #"MORE|\uFFFD|omitted|choice-e" result)))))))

(deftest a-preview-survives-resume-without-reading-the-file-again-or-authorizing-its-urls
  (with-project
    (fn [repo root]
      (let [file (io/file repo "prices.txt")
            state (io/file root "state")
            reply (http/sse {:choices [{:delta {:content "Done"} :finish_reason "stop"}]} "[DONE]")]
        (spit file "quoted amount 123\nhttps://example.invalid/unrequested")
        (http/with-provider :openai-chat [reply reply reply]
          (fn [connection requests]
            (let [settings {:workspace repo :model "test" :state-dir state :connection connection :file-mentions? true
                            :event! identity :web true :save? true :interactive? true :approve (constantly false)}
                  s (session/open-session settings)]
              (try
                (session/prompt! s "Read @prices.txt")
                (is (= "Read @prices.txt" (:content (first (:messages @(:state s))))))
                (is (str/includes? (get-in @requests [0 :body :messages 1 :content]) "quoted amount 123"))
                (is (thrown-with-msg? Exception #"declined" (session/evaluate! s "(web/read \"https://example.invalid/unrequested\")")))
                (finally ((:close! s))))
              (spit file "new amount 456")
              (let [resumed (session/open-session (assoc settings :resume (:id s)))]
                (try (session/prompt! resumed "Recall the original quote.")
                     (is (str/includes? (get-in @requests [1 :body :messages 1 :content]) "quoted amount 123"))
                     (is (not (str/includes? (pr-str @requests) "new amount 456")))
                     (finally ((:close! resumed)))))
              (let [ask (session/open-session (assoc settings :ask true))]
                (try (session/prompt! ask "Read @prices.txt")
                     (is (= "Read @prices.txt" (get-in @requests [2 :body :messages 1 :content])))
                     (finally ((:close! ask)))))
              (is (= 2 (count (history/recent settings)))))))))))
