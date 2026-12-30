(ns parensail.image.start
  "The entry of the live process. It answers the core and gives signs of life before it
  loads the program, which takes most of a start. So it needs next to nothing itself."
  (:require [clojure.java.io :as io]
            [parensail.image.pulse :as pulse]
            [parensail.protocol.link :as link])
  (:import [java.io OutputStream PrintStream]))

(defn -main [& _]
  (let [in System/in
        out System/out
        ended (promise)
        ;; What the core asks for meanwhile waits for the program.
        program (promise)
        part (fn [kind] (fn [op] (get (kind @program) op)))]
    ;; Live code can print. Only the link may write to the pipe.
    (System/setOut (PrintStream. (OutputStream/nullOutputStream)))
    (alter-var-root #'*out* (constantly (io/writer (OutputStream/nullOutputStream))))
    (let [link (link/open in out {:platform-threads? true :on-close (fn [_] (deliver ended true))
                                  :calls (part :calls) :tells (part :tells) :updates (part :updates)})]
      (pulse/begin! link)
      (try
        (let [operations ((requiring-resolve 'parensail.image.main/operations) link)]
          (pulse/stage! "program loaded")
          (deliver program operations))
        (catch Throwable e
          (.printStackTrace e)
          (System/exit 1)))
      @ended
      (System/exit 0))))
