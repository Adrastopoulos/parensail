(ns parensail.worker
  (:require [clojure.core.server :as server]
            [clojure.java.shell :refer [sh]])
  (:import [java.io StringReader]))

(def ^:private output-limit 16384)

(defn- append! [^StringBuilder buffer ^String text]
  (let [remaining (- output-limit (.length buffer))]
    (when (pos? remaining)
      (.append buffer text 0 (min remaining (.length text)))
      (when (> (.length text) remaining)
        (.append buffer "\n[output truncated]")))))

(defn -main [& _]
  (let [wire *out*
        output (StringBuilder.)]
    ;; Reserve the original stdout for the parent, even for Java interop.
    (System/setOut System/err)
    (binding [*ns* (the-ns 'user) *print-length* 100 *print-level* 12]
      (refer 'clojure.java.shell :only '[sh])
      (server/prepl
       *in*
       (fn [{:keys [tag val exception]}]
         (case tag
           (:out :err) (append! output val)
           :ret (do
                  (append! output (if exception
                                    (str "Error: " (:cause val))
                                    (pr-str val)))
                  (binding [*out* wire]
                    (prn (str output))
                    (flush))
                  (.setLength output 0))
           :tap nil))
       :stdin (StringReader. "")))
    (shutdown-agents)))
