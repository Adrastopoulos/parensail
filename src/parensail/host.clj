(ns parensail.host
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.sandbox :as sandbox])
  (:import [java.io IOException InputStream]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.nio.file FileVisitOption Files Path]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration]
           [java.util.concurrent TimeUnit]))

(defn approve! [approve action]
  (when-not (approve action) (throw (ex-info "Host request declined." {:declined true}))))

(defn- read-output [^InputStream stream]
  (with-open [in stream]
    (let [limit 262144
          bytes (.readNBytes in (inc limit))]
      (if (> (alength bytes) limit)
        (do (.transferTo in (java.io.OutputStream/nullOutputStream))
            (str (String. bytes 0 limit StandardCharsets/UTF_8) "\n[output truncated]"))
        (String. bytes StandardCharsets/UTF_8)))))

(defn- host-command [workspace args]
  (let [builder (.directory (ProcessBuilder. ^java.util.List args) (io/file workspace))
        env (.environment builder)]
    (.clear env)
    (doseq [k ["HOME" "PATH" "TMPDIR" "JAVA_HOME" "LANG"]
            :let [v (System/getenv k)] :when v]
      (.put env k v))
    builder))

(defn- execute [^ProcessBuilder builder]
  (try
    (let [proc (.start (.redirectErrorStream builder true))
          output (future (read-output (.getInputStream proc)))]
      (.close (.getOutputStream proc))
      (try
        (when-not (.waitFor proc 120 TimeUnit/SECONDS)
          (throw (ex-info "Project command exceeded 120 seconds." {})))
        {:exit (.exitValue proc) :out (deref output 3000 "[output pipe left open]")}
        (finally
          (with-open [children (.descendants proc)]
            (run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children))))
          (.destroyForcibly proc)
          (.close (.getInputStream proc)))))
    (catch IOException e (throw (ex-info "Unable to launch the command." {} e)))))

(defn- arguments [args]
  (when-not (and (seq args) (every? string? args) (not (str/blank? (first args))))
    (throw (ex-info "Expected a command followed by string arguments." {})))
  (vec args))

(defn project [{:keys [workspace paths]} & args]
  (let [argv (arguments args)
        scratch (Files/createTempDirectory "parensail-cmd" (make-array FileAttribute 0))]
    (try
      (execute (sandbox/project-command workspace (when paths @paths) (.toFile scratch) argv))
      (finally
        ;; Project commands may leave symlinks here. Never walk through them.
        (with-open [tree (Files/walk scratch (make-array FileVisitOption 0))]
          (run! #(Files/deleteIfExists ^Path %) (reverse (iterator-seq (.iterator tree)))))))))

(defn run [{:keys [workspace approve]} & args]
  (let [argv (arguments args)]
    (approve! approve {:outside-sandbox argv :cwd workspace})
    (execute (host-command workspace argv))))

(defn fetch [approve url]
  (let [uri (when (string? url) (try (URI/create url) (catch IllegalArgumentException _ nil)))]
    (when-not (and uri (.getHost uri) (not (.getUserInfo uri))
                   (#{"https" "http"} (.getScheme uri)))
      (throw (ex-info "Expected an HTTP(S) URL without credentials." {})))
    (approve! approve {:GET (.toASCIIString uri)})
    ;; A redirect changes the authorized destination. Return it for a separate request.
    (try
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (-> (HttpRequest/newBuilder uri) (.timeout (Duration/ofSeconds 30)) .build)
              handler (HttpResponse$BodyHandlers/limiting (HttpResponse$BodyHandlers/ofString) 1048576)
              response (.send client request handler)]
          (cond-> {:status (.statusCode response) :body (.body response)}
            (.isPresent (.firstValue (.headers response) "location"))
            (assoc :location (.get (.firstValue (.headers response) "location"))))))
      (catch IOException e (throw (ex-info "HTTP read failed or exceeded 1 MiB." {} e))))))
