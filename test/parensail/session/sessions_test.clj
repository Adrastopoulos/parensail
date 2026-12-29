(ns parensail.session.sessions-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.commands.chat.resume :as resume]
            [parensail.core :refer [with-core]]
            [parensail.session.history :as history]
            [parensail.session.sessions :as sessions]
            [parensail.ui.terminal :as term])
  (:import [java.io Closeable File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private item
  {:id "abcdef01-1234-5678-9012-345678901234" :updated-at 1000 :title "Fix rounding" :interrupted? false
   :workspace (str (System/getProperty "user.home") "/code/billing") :local? false})

(deftest a-list-shows-where-each-session-was-and-an-id-that-selects-it
  (let [twin (assoc item :id "abcdef01-9999-5678-9012-345678901234" :workspace nil :interrupted? true)
        other (assoc item :id "00000000-1234-5678-9012-345678901234" :workspace "/tmp/a\u001b[31m\nb")
        rows (str/split-lines (sessions/listing [item twin other]))]
    (is (= 3 (count rows)))
    (is (= [(:id item) (:id twin) "00000000"] (map #(first (str/split % #" ")) rows)))
    (is (str/ends-with? (first rows) "  ~/code/billing  Fix rounding"))
    (is (str/ends-with? (second rows) "  unknown directory  [interrupted] Fix rounding"))
    (is (str/ends-with? (last rows) "  /tmp/a�[31m�b  Fix rounding"))
    (doseq [{:keys [id]} [item twin]]
      (is (= [id] (map :id (sessions/matching [item twin other] id)))))
    (is (str/ends-with? (sessions/describe item) "  billing  Fix rounding"))
    (is (str/ends-with? (sessions/describe (assoc item :workspace "/")) "  /  Fix rounding"))
    (is (str/ends-with? (sessions/describe (dissoc item :workspace)) ":00  Fix rounding"))))

(deftest resume-without-an-argument-lists-every-directory-newest-first
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "sessions" (make-array FileAttribute 0))))
        settings (fn [name] {:workspace (str (doto (io/file root name) .mkdir)) :state-dir (io/file root "state")
                             :save? true})
        save! (fn [settings title time]
                (with-open [^Closeable session (history/open-session settings nil)]
                  (history/save! session {:model "offline" :messages [] :pending title})
                  (.setLastModified ^File (:path session) time)))
        said (fn [settings] (let [out (atom nil)]
                              (with-redefs [term/message! (fn [_ text] (reset! out text))]
                                (with-core settings
                                  #((:show resume/command) {} ((:run resume/command) {:settings settings}))))
                              @out))]
    (try
      (is (= "No saved sessions." (said (settings "here"))))
      (save! (settings "here") "First" 1000)
      (save! (settings "there") "Second" 2000)
      (save! (settings "here") "Third" 3000)
      (is (= [[(str root "/here") "Third"] [(str root "/there") "Second"] [(str root "/here") "First"]]
             (map #(take-last 2 (str/split % #"  ")) (str/split-lines (said (settings "here"))))))
      (is (= ["Third" "First"] (map :title (history/recent (settings "here")))))
      (is (thrown-with-msg? Exception #"disabled" (said (assoc (settings "here") :save? false))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
