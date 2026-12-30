(ns parensail.workspace.host
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform.program :as program]
            [parensail.workspace.command-line :as command-line]
            [parensail.workspace.failure :as failure]
            [parensail.workspace.home :as home]
            [parensail.workspace.output :as output]
            [parensail.security.policy :as policy]
            [parensail.workspace.process :as process]
            [parensail.security.sandbox :as sandbox])
  (:import [java.io IOException InputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration]
           [java.util.concurrent TimeUnit]))

(defn approve! [approve action]
  (when-not (approve action) (throw (ex-info "Host request declined." {:declined true}))))

(def ^:private value-limit
  "The bytes of :out and of :err that a result has."
  (* 256 1024))

(defn- read-output!
  "Copies a stream to outputs until its end. progress! gets the last text of each part."
  [^InputStream stream outputs progress!]
  (with-open [in stream]
    (let [buffer (byte-array 8192)]
      (loop []
        (let [n (.read in buffer)]
          (when-not (neg? n)
            (doseq [output outputs] (output/append! output buffer 0 n))
            ;; Never wait for a newline or buffer a whole build log for the UI.
            (when progress!
              (let [size (min n 512)]
                (progress! (String. buffer (- n size) size StandardCharsets/UTF_8))))
            (recur)))))))

(defn command
  "A command on the host, without the variables that hold our credentials."
  ^ProcessBuilder [workspace args]
  (let [builder (.directory (ProcessBuilder. ^java.util.List args) (io/file workspace))
        env (.environment builder)]
    (.clear env)
    (doseq [k ["HOME" "PATH" "TMPDIR" "JAVA_HOME" "LANG" "SSH_AUTH_SOCK"
               ;; Containers and the browser on Linux.
               "XDG_RUNTIME_DIR" "DBUS_SESSION_BUS_ADDRESS" "DISPLAY" "WAYLAND_DISPLAY" "XAUTHORITY"]
            :let [v (System/getenv k)] :when v]
      (.put env k v))
    builder))

(def ^:dynamic *commands*
  "An atom with the processes that a job runs, so that they can be ended also when
  the job does not react."
  nil)

(defn execute
  "Runs a command without input. Returns :exit, :out and, if there is any, :err.
  Of a long stream these have the start and the end, and :cut? is true. log is an
  output that gets both streams in their order. read-stdout takes the output
  instead, and its value is :stdout."
  [^ProcessBuilder builder {:keys [progress! read-stdout log]} timeout]
  (try
    (let [proc (process/launch! #(program/start! builder))
          out (output/open), err (output/open)
          copy (fn [stream output] (future (read-output! stream (cond-> [output] log (conj log)) progress!)))]
      (some-> *commands* (swap! conj proc))
      (try
        (let [parsed (when read-stdout (future (with-open [in (.getInputStream proc)] (read-stdout in))))
              copies [(or parsed (copy (.getInputStream proc) out)) (copy (.getErrorStream proc) err)]]
          (if timeout
            (when-not (.waitFor proc (long timeout) TimeUnit/SECONDS)
              (throw (ex-info (str "Command exceeded " timeout " seconds."
                                   (when-not (zero? (+ (output/total out) (output/total err)))
                                     (str " Its last output:\n" (output/ending out 2000) (output/ending err 2000)))) {})))
            (.waitFor proc))
          ;; A process that the command left behind can keep a stream open.
          (doseq [copy copies] (deref copy 3000 nil))
          (cond-> {:exit (.exitValue proc)}
            parsed (assoc :stdout (deref parsed 0 nil))
            (not parsed) (assoc :out (output/excerpt out value-limit))
            (pos? (output/total err)) (assoc :err (output/excerpt err value-limit))
            (some #(output/cut? % value-limit) [out err]) (assoc :cut? true)))
        (finally
          (process/terminate! proc)
          (some-> *commands* (swap! disj proc))
          (.close (.getInputStream proc))
          (.close (.getErrorStream proc)))))
    (catch IOException e (throw (ex-info "Unable to launch the command." {} e)))))

(defn- arguments [args]
  (when-not (and (seq args) (every? string? args) (not (str/blank? (first args))))
    (throw (ex-info "Expected a command followed by string arguments." {:argument true})))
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
  [{:keys [workspace paths dirs read-only? command-timeout-seconds git home executables command-policy log]} cwd argv]
  (policy/command! command-policy cwd argv)
  (let [access {:read-paths (when paths @paths) :read-only? read-only? :executables executables
                :git (some-> git deref) :home home :dirs (when dirs @dirs) :cwd cwd}]
    (fn [progress!]
      (let [scratch (process/scratch!)]
        (try
          (home/link! home scratch)
          (execute (sandbox/project-command workspace access scratch argv) {:progress! progress! :log log} command-timeout-seconds)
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
  "Runs a command that the person can follow. run takes a function for its output,
  and a log. open-log! makes the log and keep-log! puts it where the agent can
  read what a result leaves out."
  [{:keys [event! workspace open-log! keep-log!]} shown run]
  (when event! (event! {:type :command :args shown}))
  (let [log (if open-log! (open-log!) (output/open))
        {:keys [cut?] :as result} (run (when event! #(event! {:type :output :text %})) log)]
    (when event! (event! {:type :exit :workspace workspace :exit (:exit result) :out (failure/cause result)}))
    (cond-> (dissoc result :cut?)
      (and cut? keep-log!) (assoc :full (keep-log! log (str/join " " shown) (:exit result))))))

(defn run
  "One string is a shell line and several are exact arguments, as for sh in the worker."
  [{:keys [workspace approve command-timeout-seconds] :as session} & args]
  (let [argv (argv args)]
    (approve! approve {:outside-sandbox argv :cwd workspace})
    ;; Downloads and builds are slow. The person sees the output and can stop it.
    (watched session [(command-line/text argv)]
             #(execute (command workspace argv) {:progress! %1 :log %2} command-timeout-seconds))))

(defn fetch [approve url]
  (let [uri (when (string? url) (try (URI/create url) (catch IllegalArgumentException _ nil)))]
    (when-not (and uri (.getHost uri) (not (.getUserInfo uri))
                   (#{"https" "http"} (.getScheme uri)))
      (throw (ex-info "Expected an HTTP(S) URL without credentials." {:argument true})))
    (approve! approve {:GET (.toASCIIString uri)})
    ;; A redirect changes the authorized destination. Return it for a separate request.
    (try
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (-> (HttpRequest/newBuilder uri) (.timeout (Duration/ofSeconds 30)) .build)
              handler (HttpResponse$BodyHandlers/limiting (HttpResponse$BodyHandlers/ofString) 1048576)
              response (.send client request handler)
              header #(.orElse (.firstValue (.headers response) %) nil)
              status (.statusCode response)
              location (when (<= 300 status 399) (header "location"))
              content-type (header "content-type")
              ;; The result goes into the chat. Never copy cookies, challenges or custom headers.
              headers (into (sorted-map)
                            (for [name (cond-> ["content-type" "content-language" "last-modified" "retry-after"] location (conj "location"))
                                  :let [text (header name)] :when text]
                              [name (subs text 0 (min 300 (count text)))]))]
          (cond-> {:status status :headers headers :body (.body response)}
            location (assoc :location location)
            content-type (assoc :content-type content-type))))
      (catch IOException e (throw (ex-info "HTTP read failed or exceeded 1 MiB." {} e))))))
