(ns parensail.release-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.agent.introspection :as introspection]
            [parensail.release :as release]
            [parensail.repl.host :as repl]
            [parensail.ui.ribbon :as ribbon])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private path "src/parensail/ui/ribbon.clj")

(defn- build [revision change]
  {:build {:revision revision} :launch ["same"] :loader (.getContextClassLoader (Thread/currentThread))
   :files (delay (update (select-keys @(introspection/files) [path]) path change))})

(deftest a-release-replaces-functions-and-a-broken-one-changes-nothing
  (let [running (build "a" identity)
        better (build "b" #(str/replace % "\"—\"" "\"none\""))
        tokens #(ribbon/tokens nil)]
    (try
      (is (= "—" (tokens)))
      (doseq [[release take-over! message] [[(build "b" #(str % "\n(defn broken [")) #(is false) #"ribbon does not load"]
                                            [better #(do (is (= "none" (tokens))) (throw (ex-info "No answer." {}))) #"No answer"]]]
        (is (thrown-with-msg? Exception message (release/replace! running release take-over!)))
        (is (= "—" (tokens))))
      (is (= {:revision "b"} (release/replace! running better (constantly nil))))
      (is (= "none" (tokens)))
      (finally (release/replace! better running (constantly nil))
               (reset! @#'release/current nil)))))

(deftest only-a-release-with-the-same-libraries-and-jdk-loads-without-a-restart
  (let [running (build "a" identity)]
    (is (nil? (release/problem running (build "b" identity))))
    (is (= [false true true true]
           (map (comp boolean :restart?) [(release/problem running running)
                                          (release/problem running (assoc (build "b" identity) :launch ["other"]))
                                          (release/problem nil (build "b" identity))
                                          (release/problem running (assoc (build "b" identity) :files (delay {})))])))))

(deftest a-running-repl-gets-new-functions-and-keeps-its-definitions
  (let [dir (.getCanonicalFile (.toFile (Files/createTempDirectory "adopt" (make-array FileAttribute 0))))
        op (fn [value] {:usage "help" :invoke (constantly value)})
        worker (repl/start (str dir) {:operations {"tool/old" (op 1)}})]
    (try
      (repl/evaluate worker "(def kept 41)")
      (let [worker (repl/adopt! worker {"tool/old" (op 2) "tool/new" (op 3) "fresh/one" (op 4)})]
        (is (= "[41 2 3 4]" (repl/evaluate worker "[kept (tool/old) (tool/new) (fresh/one)]"))))
      (finally (.close ^java.io.Closeable worker)
               (run! io/delete-file (reverse (file-seq dir)))))))
