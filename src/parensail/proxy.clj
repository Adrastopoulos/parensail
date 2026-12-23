(ns parensail.proxy
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpClient$Version HttpRequest
            HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(defn connect [base-url api-key]
  (let [base (str/replace base-url #"/+$" "")
        uri (URI/create base)]
    (when-not (and (.getHost uri) (not (.getUserInfo uri))
                   (not (.getQuery uri)) (not (.getFragment uri))
                   (or (= "https" (.getScheme uri))
                       (and (= "http" (.getScheme uri))
                            (#{"localhost" "127.0.0.1" "[::1]"} (.getHost uri)))))
      (throw (ex-info "Use an HTTPS or loopback CLIProxyAPI address." {})))
    {:url (if (str/ends-with? base "/v1") base (str base "/v1"))
     :key api-key
     :client (-> (HttpClient/newBuilder)
                 (.version HttpClient$Version/HTTP_1_1)
                 (.connectTimeout (Duration/ofSeconds 10))
                 .build)}))

(defn- request [{:keys [^HttpClient client url key]} path body]
  (let [builder (-> (HttpRequest/newBuilder (URI/create (str url path)))
                    (.header "User-Agent" "parensail")
                    (.timeout (Duration/ofMinutes 3)))]
    (when-not (str/blank? key)
      (.header builder "Authorization" (str "Bearer " key)))
    (when body
      (.header builder "Content-Type" "application/json")
      (.POST builder (HttpRequest$BodyPublishers/ofString (json/write-str body))))
    (let [response (.send client (.build builder) (HttpResponse$BodyHandlers/ofInputStream))
          status (.statusCode response)
          reader (io/reader (.body response) :encoding "UTF-8")]
      (if (= 200 status)
        reader
        (with-open [r reader]
          (let [message (try (get-in (json/read r) ["error" "message"])
                             (catch Exception _ nil))]
            (throw (ex-info (str "CLIProxyAPI HTTP " status
                                 (when (string? message)
                                   (str ": " (if (str/blank? key) message
                                                (str/replace message key "[redacted]")))))
                            {:status status}))))))))

(defn models [connection]
  (with-open [r (request connection "/models" nil)]
    (->> (get (json/read r) "data") (map #(get % "id")) sort)))

(def ^:private repl-tool
  {:type "function"
   :function {:name "repl"
              :description "Evaluate Clojure in the session's persistent workspace JVM. Returns printed output and the last value."
              :parameters {:type "object" :required ["code"] :additionalProperties false
                           :properties {:code {:type "string"}}}}})

(defn- merge-call [calls {:keys [index id function]}]
  ;; Providers may interleave argument fragments for several calls.
  (let [call (get calls index {:type "function" :function {:arguments (StringBuilder.)}})]
    (when-let [part (:arguments function)]
      (.append ^StringBuilder (get-in call [:function :arguments]) ^String part))
    (assoc calls index (cond-> call
                         (seq id) (assoc :id id)
                         (seq (:name function)) (assoc-in [:function :name] (:name function))))))

(defn- finish [reason text calls]
  (cond
    (and (= reason "stop") (empty? calls) (pos? (count text)))
    {:role "assistant" :content (str text)}

    (and (= reason "tool_calls") (seq calls) (every? (comp seq :id) (vals calls)))
    {:role "assistant" :content (str text)
     :tool_calls (mapv #(update-in % [:function :arguments] str) (vals calls))}

    :else (throw (ex-info (str "Incomplete model response (" (or reason "no finish reason") ").") {}))))

(defn read-turn [reader emit]
  (let [text (StringBuilder.)]
    (loop [lines (seq (line-seq reader)), calls (sorted-map)]
      (when-not lines
        (throw (ex-info "CLIProxyAPI disconnected before the turn finished." {})))
      (let [line (first lines)
            data (when (str/starts-with? line "data:") (str/trim (subs line 5)))]
        (when (= "[DONE]" data) (finish nil text calls))
        (let [event (when (seq data) (json/read-str data :key-fn keyword))
              {:keys [delta finish_reason]} (first (:choices event))
              calls (reduce merge-call calls (:tool_calls delta))]
          (when (:error event) (throw (ex-info "CLIProxyAPI reported a stream error." {})))
          (when-let [part (not-empty (:content delta))]
            (.append text ^String part)
            (emit part))
          (if finish_reason
            (finish finish_reason text calls)
            (recur (next lines) calls)))))))

(defn complete [{:keys [connection model effort emit]} messages]
  (let [body (cond-> {:model model :stream true :messages messages :tools [repl-tool]}
               effort (assoc :reasoning_effort effort))]
    (with-open [r (request connection "/chat/completions" body)]
      (read-turn r emit))))
