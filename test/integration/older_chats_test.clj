(ns integration.older-chats-test
  "Every chat that a release saved opens in each later version. test/samples has
  chats of releases as they were on disk. Never change one. Add a directory when a
  release saves something in a new form."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.session.core :as session]
            [parensail.session.history :as history]
            [support.http :as http])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- copy! [^File from ^File to]
  (doseq [^File file (file-seq from) :when (.isFile file)
          :let [target (io/file to (str (.relativize (.toPath from) (.toPath file))))]]
    (io/make-parents target)
    (io/copy file target)))

(deftest chats-of-every-release-open-and-go-on
  (doseq [^File release (.listFiles (io/file "test/samples")) :when (.isDirectory release)
          ^File file (.listFiles release) :when (str/ends-with? (str file) ".jsonl")
          :let [id (str/replace (.getName file) ".jsonl" "")
                root (.getCanonicalFile (.toFile (Files/createTempDirectory "older" (make-array FileAttribute 0))))
                settings {:workspace (str (doto (io/file root "project") .mkdir)) :state-dir (io/file root "state")
                          :guidance-dir (str (io/file root "none")) :save? true :global-resume? true :event! identity}]]
    (testing (str (.getName release) " " id)
      (try
        (copy! release (io/file root "state" (apply str (repeat 64 "a"))))
        (is (some #{id} (map :id (history/all-recent settings))))
        (http/with-provider :openai-chat [(http/sse {:choices [{:delta {:content "Still here."} :finish_reason "stop"}]} "[DONE]")]
          (fn [connection requests]
            (let [{:keys [state close!] :as opened} (session/open-session (assoc settings :connection connection :resume id))
                  before (:messages @state)
                  asked (keep #(when (= "user" (:role %)) (:content %)) before)]
              (try
                (is (seq asked))
                (session/prompt! opened "Are you still there?")
                (let [sent (pr-str (:messages (:body (first @requests))))]
                  (is (every? #(str/includes? sent %) asked))
                  (is (= (some? (some :images before)) (str/includes? sent "data:image/"))))
                (is (= before (subvec (:messages @state) 0 (count before))))
                (is (= "Still here." (:content (peek (:messages @state)))))
                (finally (close!))))))
        (finally (run! io/delete-file (reverse (file-seq root))))))))
