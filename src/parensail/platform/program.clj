(ns parensail.platform.program
  "The one place that starts programs. A program that expects an answer must not wait
  for one, so its input is empty, unless the caller talks to it. The terminal is out of
  its reach too, see `parensail.platform/leave-terminal!`."
  (:import [java.io File]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent TimeUnit]))

(defn start!
  "Starts a program with an empty input."
  ^Process [^ProcessBuilder builder]
  (.start (.redirectInput builder (File. "/dev/null"))))

(defn converse!
  "Starts a program that reads what the caller writes. The caller closes this input."
  ^Process [^ProcessBuilder builder]
  (.start (.redirectInput builder ProcessBuilder$Redirect/PIPE)))

(defn ask!
  "Runs a short command of the system. Returns its :exit and its :out, in which errors
  are only with :errors?. Returns nil when it does not end within these seconds."
  [{:keys [seconds errors?]} & command]
  (let [builder (ProcessBuilder. ^java.util.List (vec command))
        proc (start! (if errors? (.redirectErrorStream builder true) (.redirectError builder ProcessBuilder$Redirect/DISCARD)))]
    (try
      ;; Read beside the wait, because a full pipe would hold the program.
      (let [out (future (with-open [in (.getInputStream proc)] (String. (.readAllBytes in) StandardCharsets/UTF_8)))]
        (when (.waitFor proc (long seconds) TimeUnit/SECONDS)
          {:exit (.exitValue proc) :out (deref out 1000 "")}))
      (finally (.destroyForcibly proc)))))
