(ns parensail.workspace.host
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.ui.command-line :as command-line]
            [parensail.workspace.home :as home]
            [parensail.security.policy :as policy]
            [parensail.workspace.process :as process]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io ByteArrayOutputStream IOException InputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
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

(defn command
  "A command on the host, without the variables that hold our credentials."
  ^ProcessBuilder [workspace args]
  (let [builder (.directory (ProcessBuilder. ^java.util.List args) (io/file workspace))
        env (.environment builder)]
    (.clear env)
    (doseq [k ["HOME" "PATH" "TMPDIR" "JAVA_HOME" "LANG" "SSH_AUTH_SOCK"]
            :let [v (System/getenv k)] :when v]
      (.put env k v))
    builder))

(defn execute
  "Runs a command without input. Returns :exit and :out, which holds only errors
  when read-stdout takes the output as :stdout."
  [^ProcessBuilder builder {:keys [progress! read-stdout]} timeout]
  (try
    ;; A client-side parser (such as the path picker) needs intact records.
    ;; Keep stderr out of these records; model commands always get bounded text.
    (let [proc (process/launch! #(.start (.redirectErrorStream builder (nil? read-stdout))))]
      (try
        (.close (.getOutputStream proc))
        (let [parsed (when read-stdout (future (with-open [in (.getInputStream proc)] (read-stdout in))))
              output (future (read-output (if parsed (.getErrorStream proc) (.getInputStream proc)) progress!))]
          (if timeout
            (when-not (.waitFor proc (long timeout) TimeUnit/SECONDS)
              (throw (ex-info (str "Command exceeded " timeout " seconds.") {})))
            (.waitFor proc))
          (cond-> {:exit (.exitValue proc) :out (deref output 3000 "[output pipe left open]")}
            parsed (assoc :stdout (deref parsed 3000 nil))))
        (finally
          (process/terminate! proc)
          (.close (.getInputStream proc))
          (.close (.getErrorStream proc)))))
    (catch IOException e (throw (ex-info "Unable to launch the command." {} e)))))

(defn- arguments [args]
  (when-not (and (seq args) (every? string? args) (not (str/blank? (first args))))
    (throw (ex-info "Expected a command followed by string arguments." {})))
  (vec args))

(defn directory
  "The workspace, or another directory that the user opened, named by its path."
  [{:keys [workspace dirs]} dir]
  (cond (or (nil? dir) (= dir workspace)) workspace
        (and dirs (some #{dir} @dirs)) dir
        :else (throw (ex-info (str "Not an open directory: " (pr-str dir) ". Ask with (project/add-dir path).") {}))))

(defn argv [args]
  (let [args (arguments args)]
    (if (next args) args (command-line/parse (first args)))))

(defn project-task
  "Capture the grants of the starting cell, not those of a later turn."
  [{:keys [workspace paths dirs read-only? command-timeout-seconds git home executables command-policy]} cwd argv]
  (policy/command! command-policy cwd argv)
  (let [access {:read-paths (when paths @paths) :read-only? read-only? :executables executables
                :git (some-> git deref) :home home :dirs (when dirs @dirs) :cwd cwd}]
    (fn [progress!]
      (let [scratch (process/scratch!)]
        (try
          (home/link! home scratch)
          (execute (sandbox/project-command workspace access scratch argv) {:progress! progress!} command-timeout-seconds)
          (finally (process/clean! scratch)))))))

(defn project
  "The last argument can be a map with the :dir to run in."
  [opts & args]
  (let [options (when (map? (last args)) (last args))
        cwd (directory opts (get options "dir"))
        argv (arguments (if options (butlast args) args))]
    ((project-task opts cwd argv) (:progress! opts))))

(defn inspect
  "Runs a built-in command that only reads the workspace. Without a writable home,
  it has nothing to prepare or clean up."
  [{:keys [workspace] :as opts} & args]
  (execute (sandbox/inspection-command workspace (arguments args)) opts nil))

(defn watched
  "Runs a command that the person can follow. run takes a function for its output."
  [{:keys [event! workspace]} shown run]
  (when event! (event! {:type :command :args shown}))
  (let [result (run (when event! #(event! {:type :output :text %})))]
    (when event! (event! (assoc result :type :exit :workspace workspace)))
    result))

(defn run
  "One string is a shell line and several are exact arguments, as for sh in the worker."
  [{:keys [workspace approve command-timeout-seconds] :as session} & args]
  (let [argv (argv args)]
    (approve! approve {:outside-sandbox argv :cwd workspace})
    ;; Downloads and builds are slow. The person sees the output and can stop it.
    (watched session [(command-line/text argv)]
             #(execute (command workspace argv) {:progress! %} (or command-timeout-seconds 600)))))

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
              response (.send client request handler)
              header #(.orElse (.firstValue (.headers response) %) nil)
              location (header "location")
              content-type (header "content-type")
              ;; They tell what serves a page. The rest is the same everywhere.
              headers (into (sorted-map)
                            (for [[name values] (.map (.headers response))
                                  :when (not (#{":status" "date" "content-length" "connection" "keep-alive" "transfer-encoding"} name))]
                              [name (let [text (str/join "; " values)] (subs text 0 (min 300 (count text))))]))]
          (cond-> {:status (.statusCode response) :headers headers :body (.body response)}
            location (assoc :location location)
            content-type (assoc :content-type content-type))))
      (catch IOException e (throw (ex-info "HTTP read failed or exceeded 1 MiB." {} e))))))
