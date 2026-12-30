(ns support.trial
  "Opens the application that is in this directory and works through one short
  chat, as a person would. That shows that the release works, and the JVM of each
  process writes a cache with the classes and profiles that this needed.
  Arguments: a directory for the caches, and an empty one for the chat. The file
  `processes` there names those that still write their cache at the end."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.launch :as launch]
            [parensail.main :as main]
            [parensail.platform :as platform]
            [parensail.protocol.acp]
            [parensail.ui.glass :as glass]
            [parensail.workspace.process :as process])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io ByteArrayOutputStream Closeable]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [org.jline.terminal Size TerminalBuilder]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(def ^:private limit-seconds 60)

;; The model

(def ^:private cells
  ["(do (session/name \"Check the total\") (file/view))"
   "(file/edit \"total.py\" \"a - b\" \"a + b\")"
   "(sh! \"cat total.py | head -5\")"
   "(->> (range 20) (filter odd?) (map #(* % %)) (reduce +))"])

(def ^:private answer
  "Fixed **the sign**. `total.py` now adds:\n\n```python\ndef total(a, b):\n    return a + b\n```\n\n| Input | Result |\n|---|---|\n| 1, 2 | 3 |\n\n- checked with the shell\n")

(defn- reply [{:strs [messages]}]
  (let [done (count (take-while #(not= "user" (get % "role")) (rseq messages)))]
    (if-let [code (get cells (quot done 2))]
      {:finish_reason "tool_calls"
       :delta {:content "Next step."
               :tool_calls [{:index 0 :id (str "call-" done) :type "function"
                             :function {:name "repl" :arguments (json/write-str {:title "Check the code" :code code :final false})}}]}}
      {:finish_reason "stop" :delta {:content answer}})))

(defn- serve! ^HttpServer []
  (doto (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
    (.createContext "/" (reify HttpHandler
                          (handle [_ exchange]
                            (with-open [^HttpExchange exchange exchange]
                              (let [chat? (= "POST" (.getRequestMethod exchange))
                                    ^String text (if chat?
                                                   (str "data: " (json/write-str {:choices [(reply (json/read (io/reader (.getRequestBody exchange))))]})
                                                        "\n\ndata: {\"choices\":[],\"usage\":{\"prompt_tokens\":900,\"completion_tokens\":20}}\n\ndata: [DONE]\n\n")
                                                   "{\"data\":[{\"id\":\"trial\",\"context_window\":200000}]}")
                                    body (.getBytes text StandardCharsets/UTF_8)]
                                (.add (.getResponseHeaders exchange) "Content-Type" (if chat? "text/event-stream" "application/json"))
                                (.sendResponseHeaders exchange 200 (alength body))
                                (.write (.getResponseBody exchange) body))))))
    .start))

;; The processes

(defn- recorded
  "The command of a worker or an image, outside the sandbox, which would not let
  its JVM write the cache."
  [caches {[java & more] :argv}]
  (let [kind (cond (some #{"parensail.image.start"} more) "image" (some #{"parensail.repl.worker"} more) "worker")]
    (if kind
      ;; Its standard output carries messages, so the JVM must not write there.
      (list* java "-Xlog:all=off:stdout" "-Xlog:all=error:stderr" (str "-XX:AOTCacheOutput=" (io/file caches (str kind ".aot"))) more)
      (cons java more))))

(def ^:private ended (atom []))
(def ^:private terminate! process/terminate!)

(defn- let-end!
  "The JVM of a worker or an image writes its cache when it ends by itself, which
  it does at the end of its input."
  [^Process proc]
  (if (.isAlive proc)
    (do (.close (.getOutputStream proc))
        ;; The end of this process would stop it.
        (swap! @@#'process/owned update :processes disj proc)
        (swap! ended conj proc))
    (terminate! proc)))

;; The person

(defn- type-lines! [^ByteArrayOutputStream screen glass]
  (let [text #(.toString screen StandardCharsets/UTF_8)
        await! (fn [wanted from]
                 (loop [n (* 50 limit-seconds)]
                   (cond (str/includes? (subs (text) from) wanted) true
                         (zero? n) (do (binding [*out* *err*] (println "The new release did not show" (pr-str wanted) "in a trial chat. The end of its screen:" (pr-str (let [t (text)] (subs t (max 0 (- (count t) 2000)))))))
                                       (.halt (Runtime/getRuntime) 1))
                         :else (do (Thread/sleep 20) (recur (dec n))))))]
    (await! "trial" 0)
    (doseq [[line wanted] [["(+ 40 2)" "42"] ["What is wrong with total.py?" "checked with"] ["(status)" "Model"]]
            :let [from (count (text))]]
      (doseq [c line] (glass/typed! glass (str c)))
      (glass/typed! glass "\r")
      (await! wanted from))
    (glass/typed! glass "(exit)\r")))

(defn- connect
  "A terminal without a window. Building the real one loads its classes."
  [options]
  (.close (-> (TerminalBuilder/builder) (.system true) (.dumb true) .build))
  (let [screen (ByteArrayOutputStream.)
        terminal (doto (LineDisciplineTerminal. "trial" "xterm-256color" screen StandardCharsets/UTF_8)
                   (.setSize (Size. 120 40)))
        glass (glass/open terminal options)]
    (Thread/startVirtualThread #(type-lines! screen glass))
    (assoc glass :close! (fn [] (glass/leave! glass) (.close ^Closeable terminal)))))

(let [[caches home] *command-line-args*
      server (serve!)
      work (doto (io/file home "work") .mkdirs)
      config (io/file home "config.edn")]
  (System/setProperty "parensail.workspace" (str work))
  (spit (io/file work "total.py") "def total(a, b):\n    return a - b\n")
  (spit config (pr-str {:provider :trial :model "trial" :guidance-dir (str (io/file home "none")) :commands true :agents true
                        :providers {:trial {:protocol :openai-chat :base-url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1")}}}))
  (with-redefs [platform/confined (partial recorded caches)
                process/terminate! let-end!
                launch/terminal? (constantly true)
                glass/connect connect]
    (main/start "--config" (str config) "--provider" "trial" "--model" "trial"))
  (.stop server 0)
  (spit (io/file home "processes") (str/join " " (map Process/.pid @ended))))
;; Its idle threads would hold this process for a minute.
(shutdown-agents)
