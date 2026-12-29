(ns parensail.history-scale-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.session.history :as history])
  (:import [java.io File RandomAccessFile]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-store [f]
  (let [root (.toFile (Files/createTempDirectory (.toPath (io/file ".")) "journal-" (make-array FileAttribute 0)))]
    (try
      (f {:workspace (doto (io/file root "project") .mkdir) :state-dir (io/file root "state")})
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- resume [settings id]
  (with-open [store (history/open-session settings id)] (:snapshot store)))

(deftest growing-checkpoints-and-earlier-edits
  (with-store
    (fn [settings]
      (let [initial {:model "offline" :messages [] :pending "Queued" :interrupted? true}
            transcript (into [{} {:role "user" :content "Initial"}]
                             (map #(hash-map :role "assistant" :content (str %))) (range 160))
            edited (assoc-in transcript [64 :content] "revision")
            revised {:model "offline" :interrupted? false :messages (subvec edited 1)}
            final (assoc revised :messages (subvec (assoc-in edited [1 :content] "New goal") 1 90))
            id (with-open [store (history/open-session settings nil)]
                 (history/save! store initial)
                 (is (= "Queued" (:title (first (history/recent settings)))))
                 (doseq [end (range 2 (inc (count transcript)))]
                   (history/save! store (assoc final :messages (subvec transcript 1 end))))
                 (is (= "Initial" (:title (first (history/recent settings)))))
                 (let [invalid (assoc-in transcript [96 :role] "system")]
                   (is (thrown-with-msg? Exception #"only user"
                                         (history/save! store (assoc revised :messages (subvec invalid 1))))))
                 (history/save! store revised)
                 (:id store))]
        (is (= revised (resume settings id)))
        (with-open [store (history/open-session settings id)] (history/save! store final))
        (is (= final (resume settings id)))
        (is (= "New goal" (:title (first (history/recent settings)))))
        (with-open [store (history/open-session settings id)] (history/save! store initial))
        (is (= initial (resume settings id)))
        (is (= "Queued" (:title (first (history/recent settings)))))))))

(deftest a-torn-result-keeps-the-last-complete-provisional-batch
  (with-store
    (fn [settings]
      (let [call (fn [id] {:id id :type "function" :function {:name "repl" :arguments "{}"}})
            skipped (fn [id] {:role "tool" :tool_call_id id :skipped? true :content "Interrupted."})
            batch {:model "offline" :interrupted? true
                   :messages [{:role "user" :content "Check both shards."}
                              {:role "assistant" :content "" :tool_calls [(call "a") (call "b")]}
                              (skipped "a") (skipped "b")]}
            partial (assoc-in batch [:messages 2] {:role "tool" :tool_call_id "a" :content "Done"})
            done (assoc-in partial [:messages 3] {:role "tool" :tool_call_id "b" :content "Done"})
            corrected (update partial :messages conj {:role "user" :content "Do not retry shard B."})
            [id path] (with-open [store (history/open-session settings nil)]
                        (doseq [snapshot [batch partial done]] (history/save! store snapshot))
                        [(:id store) (:path store)])]
        (is (= done (resume settings id)))
        (with-open [file (RandomAccessFile. ^File path "rw")]
          (.setLength file (dec (.length file))))
        (is (= partial (resume settings id)))
        (with-open [store (history/open-session settings id)] (history/save! store corrected))
        (is (= corrected (resume settings id)))))))

(deftest torn-large-round-never-reappears-after-another-save
  (with-store
    (fn [settings]
      (let [pending {:model "offline" :pending "Review" :interrupted? true :messages []}
            round {:model "offline" :interrupted? true
                   :messages [{:role "user" :content "Review again"}
                              {:role "assistant" :content "" :tool_calls
                               [{:id "t" :type "function" :function {:name "repl" :arguments "{}"}}]}
                              {:role "tool" :tool_call_id "t" :content (.repeat "é\n" 1500)}]}
            replacement (assoc pending :pending "New request")]
        (doseq [boundary [:inside-array :after-array :inside-state :before-lf]]
          (let [[id ^File path] (with-open [store (history/open-session settings nil)]
                                  (history/save! store pending)
                                  (history/save! store round)
                                  [(:id store) (:path store)])]
            (with-open [file (RandomAccessFile. path "rw")]
              (.readLine file)
              (.readLine file)
              (let [end (.getFilePointer file)]
                (.setLength file (case boundary
                                   :inside-array 8192 :after-array end
                                   :inside-state (inc end) :before-lf (dec (.length file))))))
            (is (= pending (resume settings id)))
            (is (= "Review" (some #(when (= id (:id %)) (:title %)) (history/recent settings))))
            (with-open [store (history/open-session settings id)] (history/save! store replacement))
            (is (= replacement (resume settings id)))))))))
