(ns parensail.runtime-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.runtime :as runtime])
  (:import [java.net URL URLClassLoader]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.jar JarEntry JarOutputStream]))

(defn- with-directory [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "runtime" (make-array FileAttribute 0))))]
    (try (f root)
         ;; A file behind a link is listed twice.
         (finally (run! #(Files/deleteIfExists (.toPath %)) (reverse (file-seq root)))))))

(defn- jar! [file entries]
  (with-open [out (JarOutputStream. (io/output-stream file))]
    (doseq [[path text] entries]
      (.putNextEntry out (JarEntry. path))
      (.write out (.getBytes text))
      (.closeEntry out)))
  file)

(defn- identify [& files]
  (with-open [loader (URLClassLoader. (into-array URL (map io/as-url files)) nil)]
    (runtime/identify loader)))

(deftest an-installed-jar-keeps-its-recorded-build-after-the-installation-is-replaced
  (with-directory
    (fn [root]
      (let [file (io/file root "app.jar")
            install! #(jar! file {"parensail/build.edn" (pr-str {:revision % :built-at "2026-01-02T03:04:05Z"})})
            running (identify (install! "0a1b-dirty"))]
        (install! "ffff")
        (is (= {:mode :installed :revision "0a1b-dirty" :built-at "2026-01-02T03:04:05Z"} running))
        ;; Even the checkout that built the JAR does not change it.
        (is (= [false "0a1b-dirty"]
               ((juxt :workspace-source? :revision) (runtime/describe running {:workspace root}))))))))

(deftest a-build-without-a-known-commit-never-claims-a-revision
  (with-directory
    (fn [root]
      (let [exported (identify (jar! (io/file root "export.jar") {"parensail/build.edn" "{:revision nil}"}))
            foreign (identify (jar! (io/file root "other.jar") {"parensail/system.md" ""}))
            source (io/file root "my checkout/src/parensail/runtime.clj")]
        (io/make-parents source)
        (spit source "")
        ;; A record that somebody left in a checkout does not describe its current files.
        (spit (io/file (.getParentFile source) "build.edn") "{:revision \"0a1b\"}")
        (let [checkout (identify (io/file root "my checkout/src"))]
          (is (= [[:installed nil] [:unknown nil] [:source nil]]
                 (map (juxt :mode :revision) [exported foreign checkout])))
          (is (= #{"unknown"} (into #{} (map #(:revision (runtime/describe % {:workspace root})))
                                    [exported foreign checkout]))))))))

(deftest workspace-edits-count-only-when-the-running-source-is-in-the-workspace
  (with-directory
    (fn [root]
      (let [checkout (io/file root "app")
            source (io/file checkout "src/parensail/runtime.clj")
            other (io/file root "app-old")
            alias (io/file root "alias")]
        (io/make-parents source)
        (spit source "")
        (.mkdir other)
        (Files/createSymbolicLink (.toPath alias) (.toPath checkout) (make-array FileAttribute 0))
        (let [running (identify (io/file checkout "src"))
              described #(runtime/describe running {:workspace %})]
          (is (= [true true true true false]
                 (map (comp :workspace-source? described) [checkout root alias (.getParentFile source) other])))
          ;; The model can send these facts to a provider.
          (is (not (str/includes? (pr-str (described other)) (str root)))))))))

(deftest comparing-a-local-commit-does-not-claim-an-unverified-checkout-is-current
  (let [comparison (fn [build head]
                     (:comparison (runtime/describe {:mode :installed :revision build} {:head head})))]
    (is (= :unknown (comparison nil "abc")))
    (is (= :unknown (comparison "abc" nil)))
    (is (= :different (comparison "abc" "def")))
    (is (= :same-head (comparison "abc-dirty" "abc")))))

(deftest the-public-facts-of-this-process-hold-no-path
  (is (= {:mode :source :revision nil} (runtime/info))))
