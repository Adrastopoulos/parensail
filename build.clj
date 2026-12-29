(ns build
  "Compiles the sources in this directory, with `classes` as the compile path,
  and packages them as parensail.jar. Writes the Java arguments of a launch."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io PrintStream]
           [java.util.spi ToolProvider]))

(run! compile '[parensail.main parensail.image.main parensail.repl.worker parensail.protocol.acp parensail.protocol.a2a.sdk])

;; Package the sources as data. As .clj files in the JAR they could load in place
;; of the compiled classes.
(spit "classes/parensail/sources.edn" (pr-str ((requiring-resolve 'parensail.agent.introspection/snapshot) "src")))

;; Without compression, because a launch reads it each time.
(let [src (.toPath (io/file "src"))
      data (for [file (file-seq (io/file "src"))
                 :when (and (.isFile file) (not (str/ends-with? (str file) ".clj")))
                 arg ["-C" "src" (str (.relativize src (.toPath file)))]]
             arg)
      args (into ["--create" "--no-compress" "--file" "parensail.jar" "-C" "classes" "."] data)]
  (when-not (zero? (.run ^ToolProvider (.get (ToolProvider/findFirst "jar")) ^PrintStream System/out ^PrintStream System/err (into-array String args)))
    (throw (ex-info "Cannot create parensail.jar." {}))))

(let [{:keys [jvm-opts main-opts]} (get-in (edn/read-string (slurp "deps.edn")) [:aliases :run])
      here (str (System/getProperty "user.dir") "/")
      portable? (System/getProperty "parensail.portable")
      libraries (for [path (str/split (System/getProperty "java.class.path") #":") :when (str/ends-with? path ".jar")]
                  (cond-> path portable? (str/replace-first here "")))
      java (concat jvm-opts
                   (if portable?
                     ["-Dparensail.deps=deps"]
                     [(str "-Dparensail.clojure=" (System/getProperty "parensail.clojure")) "-Dparensail.deps=../../deps"])
                   ["-cp" (str/join ":" (cons "parensail.jar" libraries)) "clojure.main"])
      write! (fn [file args] (spit file (str/join "\n" (map pr-str args))))]
  (assert (every? #(= (boolean portable?) (not (.isAbsolute (io/file %)))) libraries))
  (write! "launch.args" (concat java main-opts))
  (write! "trial.args" java))

(spit ".jdk" (System/getProperty "java.home"))
