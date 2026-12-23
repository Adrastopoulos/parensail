(ns parensail.interaction
  "One foreground editor, one serial background lane for session mutations."
  (:require [clojure.string :as str]
            [parensail.terminal :as term])
  (:import [java.util.concurrent LinkedBlockingQueue ThreadPoolExecutor TimeUnit]))

(defn- request-text [{:keys [cell outside-sandbox GET mcp tool arguments read-only-review model] :as action}]
  (cond
    cell (str "Evaluate in workspace:\n" cell)
    outside-sandbox (str "Run on host: " (str/join " " (map pr-str outside-sandbox)))
    GET (str "HTTP GET " (pr-str GET))
    mcp (str "MCP " (name mcp) " · " (or tool "list tools") (when arguments (str " " (pr-str arguments))))
    read-only-review (str "Start read-only reviewer " model ": " read-only-review)
    :else (pr-str action)))

(defn decide! [pending id answer]
  (when-let [{:keys [token decision action] :as request} @pending]
    (when (and (or (nil? id) (= id token))
               (not (and (:cell action) (= answer :session)))
               (compare-and-set! pending request nil))
      (deliver decision answer)
      true)))

(defn- ask! [ui pending action]
  (let [token (subs (str (random-uuid)) 0 4)
        request {:token token :decision (promise) :action action}]
    (reset! pending request)
    (try
      (term/status! ui "Permission")
      (term/message! ui (str (request-text action) "\n  Alt+Y once   "
                             (when-not (:cell action) "Alt+A exact request   ")
                             "Alt+N deny   ·   /allow " token " or /deny " token
                             "\n  /permissions auto skips ungranted actions without waiting"))
      (let [answer @(:decision request)]
        (case answer
          :skip (throw (ex-info "Skipped by the user. Continue without this action." {}))
          :session (term/message! ui "This exact request is allowed for the session.")
          true (term/message! ui "Allowed once.")
          nil)
        answer)
      (finally (compare-and-set! pending request nil)))))

(defn events [ui verbose]
  (let [partial (atom nil)
        last-cell (atom nil)
        finish (fn [] (when-let [flush (first (reset-vals! partial nil))] (flush nil)))]
    {:last-cell last-cell
     :finish! finish
     :event!
     (fn [{:keys [type code text error? action]}]
       (when-not (= :delta type) (finish))
       (case type
         :delta (do
                  (when-not @partial
                    (term/status! ui "Responding")
                    (term/message! ui "Parensail")
                    (reset! partial (term/stream ui)))
                  (@partial text))
         :cell (do (swap! (:activity ui) update :cells inc)
                   (reset! last-cell {:code code})
                   (when verbose (term/message! ui (str "  Clojure  " code))))
         :result (do (swap! last-cell assoc :result text)
                     (when (and verbose (not error?)) (term/message! ui (str "  Result   " text))))
         :host (term/status! ui (cond (:outside-sandbox action) "Host command"
                                      (:mcp action) "MCP" (:GET action) "Fetching" :else "Working"))
         :notice (term/message! ui text)
         :status (term/status! ui text)))}))

(defn begin [ui pending verbose]
  (let [executor (ThreadPoolExecutor. 1 1 0 TimeUnit/SECONDS (LinkedBlockingQueue.)
                                      (.factory (Thread/ofVirtual)))
        ticker (Thread/startVirtualThread
                (fn []
                  (try (while (not (.isShutdown executor))
                         (Thread/sleep 1000)
                         (when @(:activity ui) (term/refresh! ui)))
                       (catch InterruptedException _))))]
    (merge (events ui verbose)
           {:ui ui :runner executor :ticker ticker :active (atom nil)
            :pending pending :approve (partial ask! ui pending)})))

(defn busy? [{:keys [^ThreadPoolExecutor runner]}]
  (or (pos? (.getActiveCount runner)) (not (.isEmpty (.getQueue runner)))))

(defn stop! [{:keys [^ThreadPoolExecutor runner active]}]
  (.clear (.getQueue runner))
  (locking active
    (when-let [^Thread thread @active] (.interrupt thread))))

(defn close! [{:keys [^ThreadPoolExecutor runner ^Thread ticker]}]
  (.interrupt ticker)
  (.shutdownNow runner)
  (.awaitTermination runner 5 TimeUnit/SECONDS))

(defn enqueue! [{:keys [ui ^ThreadPoolExecutor runner active finish!] :as interaction} f]
  (when (busy? interaction) (term/message! ui "Queued. /stop cancels this turn and clears the queue."))
  (.execute runner
            ^Runnable
            (bound-fn []
              (locking active (reset! active (Thread/currentThread)))
              (term/begin! ui)
              (try (f)
                   (catch InterruptedException _
                     (finish!)
                     (term/message! ui "Stopped."))
                   (catch clojure.lang.ExceptionInfo e
                     (finish!)
                     (when (:declined (ex-data e)) (.clear (.getQueue runner)))
                     (term/message! ui (ex-message e)))
                   (finally
                     (finish!)
                     (locking active (reset! active nil))
                     (term/finish! ui))))))
