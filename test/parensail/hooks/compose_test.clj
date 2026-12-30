(ns parensail.hooks.compose-test
  "Several maps of hooks work as one, and none of them loses a function or its end."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [parensail.hooks :as hooks])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- open
  "The hooks of a chat from these maps, and the notices for the person."
  [& parts]
  (let [notices (atom [])]
    [(hooks/open (apply hooks/compose parts) {:session "s" :notice! #(swap! notices conj %)}) notices]))

(defn- cell! [run work] (hooks/in-cell! run {:cell "c"} #{:failed} work))

(defn- observer
  "Hooks that note the start and the end of a cell."
  [events id]
  {:on-cell (fn [{:keys [cell]}]
              (swap! events conj [id :start cell])
              (fn [outcome] (swap! events conj [id outcome])))})

(deftest every-check-can-refuse-a-call
  (let [[run] (open {:before-call #(when (= "a/x" (:function %)) "No x.")}
                    {}
                    {:before-call #(when (or (:agent? %) (= ["y"] (:args %))) "No y.")})]
    (is (= "Not run. No x." (hooks/refusal run "a/x" ["y"])) "The first one says why.")
    (is (= "Not run. No y." (hooks/refusal run "a/z" ["y"])))
    (is (nil? (hooks/refusal run "a/z" [])))
    (is (= "Not run. No y." (hooks/refusal (hooks/for-agents run) "a/z" []))))
  (testing "one that fails or hangs refuses, wherever it is"
    (with-redefs [hooks/limit-ms 300]
      (doseq [broken [(fn [_] (throw (Exception. "broken"))) (fn [_] @(promise))]
              checks [[broken (constantly nil)] [(constantly nil) broken]]]
        (let [[run notices] (apply open (map #(hash-map :before-call %) checks))]
          (is (str/includes? (hooks/refusal run "a/z" []) "nothing runs without it"))
          (is (= 1 (count @notices))))))))

(deftest observers-surround-the-cell-in-order
  (doseq [[result outcome] {:done :succeeded, :failed :failed}]
    (let [events (atom [])
          [run notices] (open (observer events 1) {:on-cell (constantly nil)} (observer events 2))]
      (is (= result (cell! run #(do (swap! events conj :work) result))))
      (is (= [[1 :start "c"] [2 :start "c"] :work [2 outcome] [1 outcome]] @events))
      (is (empty? @notices)))))

(deftest an-observer-that-fails-does-not-touch-the-others
  (let [events (atom [])
        [run notices] (open (observer events 1)
                            {:on-cell (fn [_] (throw (Exception. "bad start")))}
                            {:on-cell (fn [_] (fn [_] (throw (Exception. "bad end"))))}
                            (observer events 2))]
    (is (= 42 (cell! run (constantly 42))))
    (is (= [[1 :start "c"] [2 :start "c"] [2 :succeeded] [1 :succeeded]] @events))
    (is (= 2 (count @notices)))
    (is (every? (fn [cause] (some #(str/includes? % cause) @notices)) ["bad start" "bad end"]))
    (testing "also when the cell itself throws"
      (reset! events [])
      (is (thrown-with-msg? Exception #"cell broke" (cell! run #(throw (Exception. "cell broke")))))
      (is (= [[2 :failed] [1 :failed]] (drop 2 @events))))))

(defn- eventually [f]
  (loop [n 250] (or (f) (when (pos? n) (Thread/sleep 20) (recur (dec n))))))

(defn- deaf
  "Waits for the release and ignores each interrupt."
  [release]
  (while (not (realized? release))
    (try @release (catch InterruptedException _))))

(defn- with-release [f]
  (let [release (promise)]
    (with-redefs [hooks/limit-ms 200]
      (try (f release) (finally (deliver release true))))))

(deftest an-observer-that-hangs-does-not-keep-the-others-from-their-end
  (doseq [hang [(fn [_] @(promise))
                (fn [release] (try @(promise) (catch InterruptedException _ (.interrupt (Thread/currentThread)))) @release)
                deaf]]
    (testing "at the start"
      (with-release
        (fn [release]
          (let [events (atom [])
                [run notices] (open (observer events 1) {:on-cell (fn [_] (hang release) nil)} (observer events 2))]
            (is (= 42 (cell! run (constantly 42))))
            (is (eventually #(= [[1 :start "c"] [2 :start "c"] [2 :succeeded] [1 :succeeded]] @events)))
            (is (some #(str/includes? % "did not end") @notices))))))
    (testing "at the end"
      (with-release
        (fn [release]
          (let [events (atom [])
                [run notices] (open (observer events 1) {:on-cell (fn [_] (fn [_] (hang release)))} (observer events 2))]
            (is (= 42 (cell! run (constantly 42))))
            (is (eventually #(= [[1 :start "c"] [2 :start "c"] [2 :succeeded] [1 :succeeded]] @events)))
            (is (eventually #(some (fn [text] (str/includes? text "did not end")) @notices)))))))))

(deftest a-start-that-returns-late-still-gets-the-end-of-its-cell-once
  (with-release
    (fn [release]
      (let [events (atom []) {:keys [on-cell]} (observer events 1)
            [run] (open {:on-cell (fn [cell] (deaf release) (on-cell cell))})]
        (is (= 42 (cell! run (constantly 42))))
        (is (= [] @events))
        (deliver release true)
        (is (eventually #(= [[1 :start "c"] [1 :succeeded]] @events)))
        (cell! run (constantly 42))
        (is (eventually #(= 4 (count @events))) "The end came once, and the observer works again.")))))

(deftest an-end-that-waits-longer-than-the-limit-still-comes
  (with-release
    (fn [release]
      (let [events (atom []) open? (promise) go (promise) {:keys [on-cell]} (observer events 1)
            [run] (open {:on-cell (fn [{:keys [agent?] :as cell}] (if agent? (deaf release) (on-cell cell)))})
            first-cell (future (cell! run #(do (deliver open? true) @go)))]
        (is (deref open? 5000 false))
        (is (= 2 (cell! (hooks/for-agents run) (constantly 2))) "A helper's cell, whose observer hangs.")
        (deliver go 1)
        (is (= 1 (deref first-cell 5000 nil)) "The cell does not wait for the observer of the other.")
        (is (= [[1 :start "c"]] @events))
        (deliver release true)
        (is (eventually #(= [[1 :start "c"] [1 :succeeded]] @events)))))))

(deftest an-observer-that-hangs-gets-no-more-work
  (with-release
    (fn [release]
      (let [starts (atom 0) ends (atom 0)
            [run] (open {:on-cell (fn [_] (swap! starts inc) (fn [_] (swap! ends inc) (deaf release)))}
                        {:on-cell (fn [_] (fn [_] @(promise)))})]
        (dotimes [n 5] (is (= n (cell! run (constantly n)))))
        (is (= 1 @ends) "One call hangs, not one for each cell.")
          ;; The end of the first cell came after its limit, so the second start can be before it.
        (is (>= 2 @starts))
        (deliver release true)
        (let [before @starts]
          (is (eventually #(do (cell! run (constantly 1)) (< before @starts))) "It works again when it returns."))
        (is (eventually #(= @starts @ends)))
        (is (> 5 @starts) "The cells that it missed do not come later.")))))

(deftest a-stop-loses-no-end
  (testing "while a start returns"
    (let [ends (atom []) caller (Thread/currentThread) work (atom 0)
          [run] (open (observer ends 1)
                      {:on-cell (fn [_] (.interrupt caller) (fn [outcome] (swap! ends conj [2 outcome])))})]
      (dotimes [_ 200]
        (is (thrown? InterruptedException (cell! run #(do (Thread/sleep 5000) (swap! work inc))))))
      (is (eventually #(= 600 (count @ends))))
      (is (= {[1 :start "c"] 200 [2 :stopped] 200 [1 :stopped] 200} (frequencies @ends)))
      (is (zero? @work))))
  (testing "while the ends run"
    (let [ends (atom []) ending (promise) go (promise) caller (Thread/currentThread)
          [run] (open {:on-cell (fn [_] (fn [outcome] (swap! ends conj [1 outcome])))}
                      {:on-cell (fn [_] (fn [outcome] (deliver ending true) @go (swap! ends conj [2 outcome])))})]
      (future @ending (.interrupt caller))
      (is (thrown? InterruptedException (cell! run (constantly 42))))
      (is (= [] @ends))
      (deliver go true)
      (is (eventually #(= [[2 :succeeded] [1 :succeeded]] @ends))))))

(deftest an-observer-gets-one-call-at-a-time-from-cells-that-overlap
  (let [now (atom 0) most (atom 0) cells (atom 0) together (promise)
        call! #(do (swap! most max (swap! now inc)) (Thread/sleep 1) (swap! now dec))
        [run] (open {:on-cell (fn [_] (call!) (fn [_] (call!)))})
        work #(do (when (= 8 (swap! cells inc)) (deliver together true)) (deref together 5000 false))]
    (is (every? true? (mapv deref (doall (for [run (take 8 (cycle [run (hooks/for-agents run)]))] (future (cell! run work)))))) "The cells run at the same time.")
    (is (= [1 0] [@most @now]))))

(deftest news-reaches-every-listener
  (with-redefs [hooks/patience-ms 1]
    (let [heard (atom []) waited (promise)
          broken (fn [_] (throw (Exception. "broken")))
          [run notices] (open {:on-message broken :on-waiting broken}
                              {:on-message #(swap! heard conj (:content %)) :on-waiting #(deliver waited (:reason %))})
          end! (hooks/start! run)]
      (hooks/heard! run {:role "user" :content "one"})
      (hooks/heard! run {:role "user" :content "two"})
      (hooks/waits! run {:reason "done"} (constantly true))
      (is (= "done" (deref waited 5000 nil)))
      (end!)
      (is (= ["one" "two"] @heard))
      (is (= 2 (count @notices)) "The person hears once of each event."))))

(deftest work-beside-the-chat-runs-together-and-ends-with-it
  (let [started (repeatedly 2 promise) ended (repeatedly 2 promise) told (promise)
        worker (fn [started ended] {:beside (fn [_] (try (deliver started true) @(promise) (finally (deliver ended true))))})
        end! (hooks/start! (hooks/open (apply hooks/compose {:beside (fn [_] (throw (Exception. "broken")))} (map worker started ended))
                                       {:notice! #(deliver told %)}))]
    (is (every? #(deref % 5000 false) started))
    (is (str/includes? (deref told 5000 "") "broken") "The person hears of it while the others run.")
    (is (not-any? realized? ended))
    (end!)
    (is (every? realized? ended) "The chat waits for their end.")))

(deftest names-stay-unique-and-every-map-is-checked
  (let [part (fn [function store] {:functions {function {:usage "" :invoke (fn [_] function)}} :memory {store {:find (constantly [])}}})
        whole (hooks/compose (part "a/x" "one") (part "a/y" "two"))]
    (is (= ["memory one" "memory two" "a/x" "a/y"] (hooks/listing whole)))
    (is (= "a/y" ((get-in (hooks/functions {:hooks whole}) ["a/y" :invoke]))))
    (is (= {} (hooks/compose) (hooks/compose {} {})))
    (doseq [[parts problem] [[[(part "a/x" "one") (part "a/x" "two")] #"\"a/x\" in :functions"]
                             [[(part "a/x" "one") (part "a/y" "one")] #"\"one\" in :memory"]
                             [[{:before-call (constantly nil)} nil] #"must be a map"]
                             [[{:on-cell []}] #":on-cell must be a function"]
                             [[{:before-call nil} {}] #":before-call must be a function"]
                             [[{} {:before-cal identity}] #"Unknown key: :before-cal"]]]
      (is (thrown-with-msg? Exception problem (apply hooks/compose parts))))))

(deftest one-hooks-file-composes-its-own-map-with-other-files
  (let [root (.toFile (Files/createTempDirectory "compose" (make-array FileAttribute 0)))
        file (io/file root "mine.clj")
        other (io/file root "other.clj")
        example (.getAbsolutePath (io/file "examples/git-ai.clj"))]
    (try
      (spit other "{:on-cell (constantly nil) :before-call (constantly \"Not now.\")}")
      (spit file (pr-str (list 'parensail.hooks/compose
                               '{:before-call (constantly nil) :on-cell (constantly nil)}
                               (list 'parensail.hooks/read-hooks (list 'java.io.File. (str other)))
                               (list 'parensail.hooks/read-hooks (list 'java.io.File. example)))))
      (let [whole (hooks/read-hooks file)]
        (is (= ["before-call" "on-cell"] (hooks/listing whole)))
        (is (= "Not run. Not now." (hooks/refusal (hooks/open whole {:notice! identity}) "repl" ["1"]))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
