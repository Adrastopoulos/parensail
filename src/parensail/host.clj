(ns parensail.host
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io IOException InputStream]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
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

(defn- execute [workspace args]
  (let [builder (doto (ProcessBuilder. ^java.util.List args)
                  (.directory (io/file workspace))
                  (.redirectErrorStream true))
        env (.environment builder)]
    (.clear env)
    (doseq [k ["HOME" "PATH" "TMPDIR" "JAVA_HOME" "LANG"]
            :let [v (System/getenv k)] :when v]
      (.put env k v))
    (let [proc (.start builder)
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
          (.close (.getInputStream proc)))))))

(defn run [{:keys [workspace approve]} & args]
  (when-not (and (seq args) (every? string? args) (not (str/blank? (first args))))
    (throw (ex-info "Expected a command followed by string arguments." {})))
  (approve! approve {:outside-sandbox (vec args) :cwd workspace})
  (try (execute workspace (vec args))
       (catch IOException e (throw (ex-info "Unable to launch the project command." {} e)))))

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
