(ns parensail.host
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.sandbox :as sandbox])
  (:import [java.io ByteArrayOutputStream IOException InputStream]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration]
           [java.util.concurrent TimeUnit]))

(defn approve! [approve action]
  (when-not (approve action) (throw (ex-info "Host request declined." {:declined true}))))

(defn- read-output [^InputStream stream progress!]
  (with-open [in stream]
    (let [limit 262144
          buffer (byte-array 8192)
          result (ByteArrayOutputStream.)]
      (loop [total 0]
        (let [n (.read in buffer)]
          (if (neg? n)
            (str (.toString result StandardCharsets/UTF_8) (when (> total limit) "\n[output truncated]"))
            (do
              (when (< total limit) (.write result buffer 0 (min n (- limit total))))
              ;; Never wait for a newline or buffer a whole build log for the UI.
              (when progress!
                (let [size (min n 512)]
                  (progress! (String. buffer (- n size) size StandardCharsets/UTF_8))))
              (recur (+ total n)))))))))

(defn- host-command [workspace args]
  (let [builder (.directory (ProcessBuilder. ^java.util.List args) (io/file workspace))
        env (.environment builder)]
    (.clear env)
    (doseq [k ["HOME" "PATH" "TMPDIR" "JAVA_HOME" "LANG"]
            :let [v (System/getenv k)] :when v]
      (.put env k v))
    builder))

(defn- execute [^ProcessBuilder builder {:keys [progress! read-stdout]} timeout]
  (try
    ;; A client-side parser (such as the path picker) needs intact records.
    ;; Keep stderr out of these records; model commands always get bounded text.
    (let [proc (.start (.redirectErrorStream builder (nil? read-stdout)))
          parsed (when read-stdout (future (with-open [in (.getInputStream proc)] (read-stdout in))))
          output (future (read-output (if parsed (.getErrorStream proc) (.getInputStream proc)) progress!))]
      (.close (.getOutputStream proc))
      (try
        (if timeout
          (when-not (.waitFor proc (long timeout) TimeUnit/SECONDS)
            (throw (ex-info (str "Command exceeded " timeout " seconds.") {})))
          (.waitFor proc))
        (cond-> {:exit (.exitValue proc) :out (deref output 3000 "[output pipe left open]")}
          parsed (assoc :stdout (deref parsed 3000 nil)))
        (finally
          (with-open [children (.descendants proc)]
            (run! #(.destroyForcibly ^ProcessHandle %) (iterator-seq (.iterator children))))
          (.destroyForcibly proc)
          (.close (.getInputStream proc))
          (.close (.getErrorStream proc)))))
    (catch IOException e (throw (ex-info "Unable to launch the command." {} e)))))

(defn- arguments [args]
  (when-not (and (seq args) (every? string? args) (not (str/blank? (first args))))
    (throw (ex-info "Expected a command followed by string arguments." {})))
  (vec args))

(defn project [{:keys [workspace paths read-only? command-timeout-seconds] :as opts} & args]
  (let [argv (arguments args)
        ;; Resolve the path before the command runs. The command can replace it with a link.
        scratch (str (.toRealPath (Files/createTempDirectory "parensail-cmd" (make-array FileAttribute 0))
                                  (make-array LinkOption 0)))]
    (try
      (execute (sandbox/project-command workspace {:read-paths (when paths @paths) :read-only? read-only?
                                                   :executables (:executables opts)}
                                        scratch argv) opts command-timeout-seconds)
      (finally (execute (sandbox/cleanup-command workspace scratch) nil 30)))))

(defn run [{:keys [workspace approve command-timeout-seconds]} & args]
  (let [argv (arguments args)]
    (approve! approve {:outside-sandbox argv :cwd workspace})
    (execute (host-command workspace argv) nil (or command-timeout-seconds 120))))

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
