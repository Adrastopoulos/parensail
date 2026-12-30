(ns parensail.provider
  "Model endpoints over HTTP. An adapter for each wire protocol translates the
  session history to a request, and the event stream to one assistant message."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.session.activity :as activity]
            [parensail.agent.context :as context]
            [parensail.provider.anthropic-messages :as anthropic-messages]
            [parensail.provider.openai-chat :as openai-chat]
            [parensail.provider.openai-responses :as openai-responses])
  (:import [clojure.lang ExceptionInfo]
           [java.io BufferedReader IOException InputStream]
           [java.net URI URISyntaxException URLEncoder]
           [java.net.http HttpClient HttpClient$Version HttpRequest
            HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.time Duration Instant ZonedDateTime]
           [java.time.format DateTimeFormatter DateTimeParseException]
           [java.util.concurrent CompletableFuture ExecutionException Future TimeUnit TimeoutException]
           [java.util.regex Pattern]))

(def ^:private adapters
  {:openai-chat openai-chat/adapter
   :openai-responses openai-responses/adapter
   :anthropic-messages anthropic-messages/adapter})

;; Models can reason for minutes before the first token, so this limits silence
;; and not the length of a turn. HttpRequest's own timeout includes the body.
(def ^:private silence-limit-ms (* 10 60 1000))

(def ^:private ping-limit-ms
  "How long an answer can bring nothing but signs of life. A proxy sends those also
  when the model behind it is gone."
  (* 30 60 1000))

;; Seconds before each new try of one request. The last one holds for all later tries.
(def ^:private default-retry-waits [1 2 4 8 16 32 60])

;; What the three protocols call a failure that can pass, in an error event. Such
;; an event comes after status 200, so no status tells this.
(def ^:private transient-codes
  #{"server_error" "server_is_overloaded" "slow_down" "rate_limit_exceeded"
    "api_error" "overloaded_error" "rate_limit_error" "timeout_error"})

;; Some endpoints also send status 429 when the account has no credit, which no
;; wait changes.
(def ^:private credit-codes
  #{"insufficient_quota" "billing_hard_limit_reached" "billing_error"})

(defn- endpoint [base-url]
  (let [base (str/replace (str base-url) #"/+$" "")
        ^URI uri (try (URI. base) (catch URISyntaxException _ nil))]
    (when-not (and uri (.getHost uri) (not (.getUserInfo uri))
                   (not (.getQuery uri)) (not (.getFragment uri))
                   (or (= "https" (.getScheme uri))
                       (and (= "http" (.getScheme uri))
                            (#{"localhost" "127.0.0.1" "[::1]"} (.getHost uri)))))
      (throw (ex-info "Use an HTTPS or loopback provider URL without credentials or a query." {})))
    base))

(defn- origin [base-url]
  (let [uri (URI. base-url)
        scheme (.getScheme uri)]
    [scheme (str/lower-case (.getHost uri)) (if (neg? (.getPort uri)) ({"https" 443 "http" 80} scheme) (.getPort uri))]))

(defn- route
  "A route of `connect` with its own connection. It has the key or sign-in of the
  service, so it cannot lead to another host."
  [{service :base-url :as connection} {:keys [models protocol base-url]}]
  (when-not (adapters protocol)
    (throw (ex-info (str "Unknown provider protocol in the route for " (pr-str models) ": " (pr-str protocol)) {})))
  (let [base-url (if base-url (endpoint base-url) service)]
    (when-not (= (origin service) (origin base-url))
      (throw (ex-info (str "The route for " (pr-str models) " leads to another host than its service. Add that host as a service of its own.") {})))
    {:pattern (re-pattern (str/join ".*" (map #(Pattern/quote %) (str/split models #"\*" -1))))
     :connection (assoc connection :protocol protocol :base-url base-url)}))

(defn- connection-for
  "The connection that requests to this model use: that of the first route that matches."
  [{:keys [routes] :as connection} model]
  (or (some #(when (re-matches (:pattern %) model) (:connection %)) routes)
      connection))

(defn connect
  "Returns a reusable connection. :base-url includes the version path, such as
  https://api.openai.com/v1. A nil or blank :api-key sends no credential.
  :codex-url is for a gateway that also serves the Codex API. It is the base of
  that Responses endpoint, and :base-url then has the Codex form of the model list.
  :routes is for a service that speaks more than one protocol. Each has :models, an ID
  in which * stands for any characters, the :protocol for these models and, if it
  differs, their :base-url. The first match holds. The model list, and each model
  without a route, use the :protocol and :base-url of the service.
  :retry-waits replaces the seconds before each new try of a failed model request.
  An empty one means that nothing is sent again.
  In place of :api-key, a :sign-in has :token, a function that returns the credential
  for a request now, and :renew!, which gets a refused one and returns another or nil."
  [{:keys [protocol base-url api-key sign-in codex-url routes retry-waits] :or {retry-waits default-retry-waits}}]
  (when-not (adapters protocol)
    (throw (ex-info (str "Unknown provider protocol: " (pr-str protocol)) {})))
  (let [api-key (when-not (str/blank? api-key) api-key)]
    ;; The HTTP client repeats an invalid header value in its error message.
    (when-not (re-matches #"[!-~]*" (str api-key))
      (throw (ex-info "The provider API key contains a space or an invalid character." {})))
    (let [connection (cond-> {:protocol protocol
                              :base-url (endpoint base-url)
                              :retry-waits retry-waits
                              ;; A function, so that a printed connection does not show the key.
                              :api-key (or (:token sign-in) (constantly api-key))
                              ;; The client does not follow redirects, which could send the key elsewhere.
                              :client (-> (HttpClient/newBuilder)
                                          (.version HttpClient$Version/HTTP_1_1)
                                          (.connectTimeout (Duration/ofSeconds 10))
                                          .build)}
                       sign-in (assoc :renew! (:renew! sign-in)))]
      (cond-> connection
        (seq routes) (assoc :routes (mapv #(route connection %) routes))
        codex-url (assoc :codex (connect {:protocol :openai-responses :base-url codex-url :api-key api-key
                                          :retry-waits retry-waits}))))))

(defn- connection-failed [cause]
  (ex-info (str "Provider connection failed: "
                (or (ex-message cause) (.getSimpleName (class cause))))
           {:transient true} cause))

(defn- stopped-responding []
  (ex-info "Provider stopped responding." {:transient true}))

(defn- await-io [^Future pending]
  (try
    (.get pending silence-limit-ms TimeUnit/MILLISECONDS)
    (catch TimeoutException _
      (throw (stopped-responding)))
    (catch ExecutionException e
      (throw (connection-failed (ex-cause e))))
    ;; An interrupted caller must not leave the exchange running.
    (finally (.cancel pending true))))

(defn- parse-json [text]
  (try (json/read-str text :key-fn keyword)
       (catch Exception _ (throw (ex-info "Provider sent invalid JSON." {})))))

(defn- read-json [^InputStream body]
  (parse-json (await-io (future (slurp body :encoding "UTF-8")))))

(defn- error-of [body]
  (let [body (if (sequential? body) (first body) body)]
    (or (:error body) (get-in body [:response :error]) body)))

(defn- fail [{:keys [api-key]} summary body data]
  (let [error (error-of body)
        message (if (string? error) error (:message error))
        api-key (try (api-key) (catch ExceptionInfo _ nil))]
    (throw (ex-info (cond-> summary
                      (string? message)
                      (str ": " (cond-> message api-key (str/replace api-key "[redacted]"))))
                    data))))

(defn- header [^HttpResponse response name]
  (.orElse (.firstValue (.headers response) name) nil))

(def ^:private too-long-text
  #"(?i)\b(prompt|input|context) [^\[\].'\"]{0,40}\b(too (long|large)|exceed)|\b(prompt|input|context)( is)? too (long|large)|\binput exceeds|\bcontext (length|window)")

(defn- too-long
  "What an endpoint tells about a request that does not fit in the window of its model:
  its :tokens and the :window, if it names exactly these. Nil for any other failure.
  No protocol defines this failure, so the words of the code and the message decide."
  [status body]
  (let [error (error-of body)
        {:keys [code message]} (when (map? error) error)]
    (when (or (= 413 status)
              (some #(re-find too-long-text %) [(str/replace (str code) "_" " ") (str message)]))
      (let [numbers (distinct (filter #(<= 1000 %) (keep #(parse-long (str/replace % "," "")) (re-seq #"\d[\d,]*" (str message)))))]
        (if (= 2 (count numbers))
          {:tokens (apply max numbers) :window (apply min numbers)}
          {})))))

(defn- transient-status? [status]
  (or (contains? #{408 409 429} status) (<= 500 status 599)))

(defn- asked-wait
  "The seconds that a Retry-After header asks for, as a number or a date, or nil."
  [response]
  (when-let [value (header response "Retry-After")]
    (or (some-> (parse-double value) Math/ceil long)
        (try (.toSeconds (Duration/between (Instant/now) (ZonedDateTime/parse value DateTimeFormatter/RFC_1123_DATE_TIME)))
             (catch DateTimeParseException _ nil)))))

(defn- no-credit? [status body]
  (let [error (error-of body)]
    (or (= 402 status)
        (and (map? error) (boolean (or (credit-codes (:code error)) (credit-codes (:type error))))))))

(defn- refusal
  "What the status, headers and body of a failed request tell. The OpenAI and Anthropic
  clients decide by the same rules whether to send a request again."
  [^HttpResponse response body]
  (let [status (.statusCode response)]
    {:status status
     :transient (case (header response "x-should-retry")
                  "true" true
                  "false" false
                  (and (transient-status? status) (not (no-credit? status body))))
     :too-long (too-long status body)
     :retry-after (asked-wait response)}))

(defn- refusal-summary [{:keys [renew!]} status body]
  (cond (no-credit? status body) (str "The provider account has no credit (HTTP " status ")")
        (and renew! (= 401 status)) "The provider refused the sign-in. Sign in again with (setup) (HTTP 401)"
        (#{401 403} status) (str "The provider refused the sign-in. Check its API key (HTTP " status ")")
        :else (str "Provider returned HTTP " status)))

(defn- send-once ^InputStream [{:keys [protocol base-url api-key ^HttpClient client] :as connection} path body]
  (let [builder (.header (HttpRequest/newBuilder (URI. (str base-url path))) "User-Agent" "parensail")]
    (doseq [[header value] ((:headers (adapters protocol)) (api-key))]
      (.header builder header value))
    (when body
      (.header builder "Content-Type" "application/json")
      (.POST builder (HttpRequest$BodyPublishers/ofString (json/write-str body))))
    (let [^HttpResponse response (await-io (.sendAsync client (.build builder)
                                                       (HttpResponse$BodyHandlers/ofInputStream)))
          status (.statusCode response)]
      (if (= 200 status)
        (.body response)
        (with-open [^InputStream body (.body response)]
          (let [body (try (read-json body) (catch ExceptionInfo _ nil))]
            (fail connection (refusal-summary connection status body) body (refusal response body))))))))

(defn- open
  "The body of a successful answer. A sign-in that is refused is renewed once."
  ^InputStream [{:keys [api-key renew!] :as connection} path body]
  (if-not renew!
    (send-once connection path body)
    (let [token (api-key)]
      (try (send-once (assoc connection :api-key (constantly token)) path body)
           (catch ExceptionInfo e
             (if-let [token (when (= 401 (:status (ex-data e))) (renew! token))]
               (send-once (assoc connection :api-key (constantly token)) path body)
               (throw e)))))))

(defn- codex-entries
  "The Codex form of the model list, which also has the effort levels. It lists
  two that no endpoint accepts: for ultra, Codex sends max and splits the work
  itself, and persistent is a mode of its own."
  [connection]
  ;; This parameter asks for the Codex form. With a version in it, the endpoint
  ;; leaves out what that version of Codex does not know.
  (with-open [body (open connection "/models?client_version=" nil)]
    (let [{:keys [models]} (read-json body)]
      (when-not (sequential? models)
        (throw (ex-info "Provider did not return a Codex model list. Check :codex-url." {})))
      (for [{:keys [slug supported_reasoning_levels] :as entry} models
            :let [levels (map #(or (:effort %) %) supported_reasoning_levels)]]
        (assoc entry :id slug
               ::efforts (vec (remove #{"ultra" "persistent"} levels))
               ::persistent? (boolean (some #{"persistent"} levels)))))))

(def no-list "What an address says that has no model list." "Provider did not return a model list.")

(defn- page-entries [connection path]
  (->> (iteration
        (fn [cursor]
          (with-open [body (open connection
                                 (str path (when cursor
                                             (str "?after_id=" (URLEncoder/encode ^String cursor StandardCharsets/UTF_8))))
                                 nil)]
            (let [page (read-json body)]
              (when-not (and (map? page) (contains? page :data))
                (throw (ex-info no-list {})))
              page)))
        :vf :data
        ;; Only the Anthropic list has pages.
        :kf #(when (:has_more %) (:last_id %)))
       (into [] cat)))

(defn- model-entries [connection]
  (if (:codex connection) (codex-entries connection) (page-entries connection "/models")))

(defn models
  "Returns the sorted model IDs that the endpoint lists."
  [connection]
  (sort (keep :id (model-entries connection))))

(defn listing
  "The entries of the model list as the endpoint sends them. path can ask for an order."
  [connection path]
  (filterv (comp string? :id) (page-entries connection path)))

(defn fetch
  "The JSON of another address below the base of the connection. A body makes it a POST."
  [connection path body]
  (with-open [stream (open connection path body)] (read-json stream)))

;; What limits a request. Anthropic lists only max_input_tokens, which counts the
;; prompt alone. max_tokens limits the output, so it says nothing about a request.
(def ^:private context-window-paths
  [[:context_window] [:context_length] [:max_context_length] [:max_model_len]
   [:top_provider :context_length] [:max_input_tokens]])

(defn window
  "The context window that an entry of a model list reports, in tokens, or nil."
  [entry]
  (some->> context-window-paths (keep #(get-in entry %)) (filter pos-int?) not-empty (apply min)))

(defn catalog
  "Returns the listed models as {:id string :context-window tokens} maps, sorted
  by unique ID. A model without a reported context window has no :context-window.
  When the endpoint reports different windows for one ID, the smallest one holds.
  A Codex model list adds :efforts, the levels that the model accepts, and
  :persistent? for a model with persistent reasoning."
  [connection]
  (->> (model-entries connection)
       (filter (fn [{:keys [id]}] (and (string? id) (not (str/blank? id)))))
       (group-by :id)
       (into (sorted-map))
       (mapv (fn [[id [{::keys [efforts persistent?]} :as entries]]]
               (let [windows (keep window entries)]
                 (cond-> {:id id}
                   (seq windows) (assoc :context-window (apply min windows))
                   efforts (assoc :efforts efforts)
                   persistent? (assoc :persistent? true)))))))

(defn persistent?
  "Whether this model can work with persistent reasoning here. Asks the endpoint."
  [{:keys [codex] :as connection} model]
  (boolean (when codex (some #(and (= model (:id %)) (:persistent? %)) (catalog connection)))))

(defn- next-line
  "Reads one line of body on the calling thread, or returns nil at its end.
  Only the wait for this line counts as silence."
  [^InputStream body ^BufferedReader reader]
  (let [wait (doto (CompletableFuture.)
               (.whenComplete (fn [_ timeout] (when timeout (.close body))))
               (.orTimeout silence-limit-ms TimeUnit/MILLISECONDS))
        line (try (.readLine reader) (catch IOException e e))
        silent? (not (.complete wait nil))]
    (cond
      ;; The HTTP client reports an interrupted read as an IOException.
      (Thread/interrupted) (throw (InterruptedException.))
      silent? (throw (stopped-responding))
      (instance? IOException line) (throw (connection-failed line))
      :else line)))

(defn- next-event [body reader check!]
  ;; A stream that ends inside an event did not complete it.
  (loop [data []]
    (when-let [line (next-line body reader)]
      (check!)
      (cond
        (str/starts-with? line "data:") (recur (conj data (str/triml (subs line 5))))
        (and (= "" line) (seq data)) (str/join "\n" data)
        :else (recur data)))))

(defn- events
  "The events of an answer. With patient?, the model can think as long as it likes."
  [connection body patient?]
  (let [reader (io/reader body :encoding "UTF-8")
        news (volatile! (System/nanoTime))
        check! #(when (and (not patient?) (> (- (System/nanoTime) @news) (* 1000000 (long ping-limit-ms))))
                  (throw (stopped-responding)))]
    (->> (repeatedly #(next-event body reader check!))
         (take-while #(and % (not= "[DONE]" %)))
         (map (fn [data]
                (let [event (parse-json data)]
                  (when-not (#{"ping" "keepalive"} (:type event)) (vreset! news (System/nanoTime)))
                  (when (or (:error event) (#{"error" "response.failed"} (:type event)))
                    (let [error (error-of event)
                          {:keys [code type]} (when (map? error) error)]
                      (fail connection "Provider reported a stream error" event
                            ;; Some gateways put the status of the model's own provider in the code.
                            {:too-long (too-long nil event)
                             :transient (boolean (or (transient-codes code) (transient-codes type)
                                                     (and (int? code) (transient-status? code))))})))
                  event))))))

(defn- assistant-message [stops {:keys [stop text calls]}]
  (when-not stop
    (throw (ex-info "Provider disconnected before the turn finished." {:transient true})))
  (when-not (and (or (seq calls) (seq text))
                 (every? (comp seq :id) calls)
                 (contains? (stops (if (seq calls) :calls :text)) stop))
    (throw (ex-info (str "Incomplete model response (" stop ").")
                    {:output-limit? (contains? #{"length" "max_tokens" "max_output_tokens"} stop)})))
  (cond-> {:role "assistant" :content text}
    (seq calls) (assoc :tool_calls
                       (mapv (fn [{:keys [id name arguments]}]
                               {:id id :type "function" :function {:name name :arguments arguments}})
                             calls))))

(defn- counters [{:keys [counters]} report]
  (into {} (for [[counter path] counters, :let [n (get-in report path)] :when (nat-int? n)] [counter n])))

(defn- usage-event [{:keys [cache-apart?]} {:keys [input cache-read cache-write] :as counts}]
  ;; Never feed this derived total back into the raw snapshots: later deltas may
  ;; repeat or omit any counter.
  (cond-> (assoc counts :type :usage)
    (and cache-apart? input) (assoc :input (+' input (or cache-read 0) (or cache-write 0)))))

(defn- early-title
  "Returns the title at the start of unfinished tool arguments, or nil. Finished
  arguments have none, because the cell itself is next."
  [arguments]
  (when-let [[_ literal] (re-find #"^\s*\{\s*\"title\"\s*:\s*(\"(?:[^\"\\\p{Cntrl}]|\\[\"\\/bfnrt]|\\u[0-9a-fA-F]{4}){1,120}\")"
                                  arguments)]
    (when-not (try (json/read-str arguments) (catch Exception _ nil))
      (let [title (json/read-str literal)]
        (when-not (re-find #"\p{Cntrl}|^\s*$" title) title)))))

(defn- line-counter
  "Returns a function that takes the next piece of a JSON text and returns how many
  line ends its strings had so far. A piece can end within an escape."
  []
  (let [escaped? (volatile! false) lines (volatile! 0)]
    (fn [^String piece]
      (dotimes [i (.length piece)]
        (let [c (.charAt piece i)]
          (when (and @escaped? (= c \n)) (vswap! lines inc))
          (vreset! escaped? (and (= c \\) (not @escaped?)))))
      @lines)))

(defn- progress-reporter
  "Returns a function of each event that observes how many lines of code the calls
  of this answer have so far, a few times a second. A person sees from it that a
  long cell grows."
  [call-parts observe]
  (let [counters (volatile! {}) told (volatile! nil)]
    (fn [event]
      (when-let [parts (seq (filter #(seq (:arguments %)) (call-parts event)))]
        (doseq [{:keys [index arguments]} parts]
          (let [{count-lines :count} (or (@counters index) {:count (line-counter)})]
            (vswap! counters assoc index {:count count-lines :lines (count-lines arguments)})))
        (let [lines (transduce (map :lines) + (vals @counters))]
          (when (and (pos? lines) (not= lines (:lines @told))
                     (or (nil? @told) (< 250000000 (- (System/nanoTime) (:at @told)))))
            (vreset! told {:lines lines :at (System/nanoTime)})
            (observe {:type :writing :lines lines})))))))

(defn- call-reporter
  "Returns a function of each event that observes the start of the first tool
  call and then, once, its title. Nothing else in the arguments is public."
  [call-parts observe]
  (let [status {:type :status :text "Writing code"}
        started? (volatile! false)
        untitled (volatile! nil)] ; the first call, while its title can still arrive
    (fn [event]
      (when (or (not @started?) @untitled)
        (let [parts (call-parts event)]
          (when-let [{:keys [index name]} (when-not @started? (first (filter :name parts)))]
            (vreset! started? true)
            (observe status)
            (when (= name "repl") (vreset! untitled {:index index})))
          (when-let [{:keys [index arguments]} @untitled]
            (let [arguments (transduce (comp (filter #(= index (:index %))) (map :arguments))
                                       str (str arguments) parts)
                  title (early-title arguments)]
              (vreset! untitled (when (and (not title) (< (count arguments) 1000))
                                  {:index index :arguments arguments}))
              (when title (observe (assoc status :title title))))))))))

(defn- measured-events [protocol input observe]
  (let [call-parts (:call-parts (adapters protocol))
        report-call (call-reporter call-parts observe)
        report-progress (progress-reporter call-parts observe)
        snapshot (volatile! {})]
    (map (fn [{:keys [usage message response] :as event}]
           (when-let [report (or usage (:usage message) (:usage response))]
             (let [counts (merge @snapshot (counters (adapters protocol) report))]
               (when (not= counts @snapshot)
                 (vreset! snapshot counts)
                 (observe (usage-event (adapters protocol) counts)))))
           (report-call event)
           (report-progress event)
           event)
         input)))

(defn- retry-wait
  "Milliseconds until the next try of a request after this many failures, or nil to
  give up. A failure that can pass never ends the work of its own. Only a stop does,
  or the end that unattended work has."
  [{:keys [retry-waits]} until failures {:keys [transient retry-after]}]
  (when-let [own (when transient (get retry-waits failures (peek retry-waits)))]
    ;; Agents that failed together must not all come back together.
    (let [wait (long (max (* 1000 (or retry-after 0)) (* 1000 own (- 1 (rand 0.25)))))]
      (when (or (nil? until) (.isBefore (.plusMillis (Instant/now) wait) until))
        wait))))

(def ^:private ^DateTimeFormatter clock-time (DateTimeFormatter/ofPattern "EEE HH:mm"))

(defn- when-text [wait]
  (if (< wait 120000)
    (str "in " (Math/round (/ wait 1000.0)) "s")
    (str "on " (.format clock-time (.plusNanos (ZonedDateTime/now) (* 1000000 wait))))))

(defn- retry-text [shown? wait since error]
  (let [minutes (.toMinutes (Duration/between since (Instant/now)))]
    (str (if shown? "This reply was cut off. It starts again " "Trying again ") (when-text wait)
         " · " (ex-message error)
         (when (pos? minutes) (str " · for " minutes " min now")))))

(defn- sleep-until! [^Instant end]
  ;; A sleeping computer stops the clock of Thread/sleep, but not that of the provider.
  (loop []
    (let [left (.toMillis (Duration/between (Instant/now) end))]
      (when (pos? left)
        (Thread/sleep (min left 10000))
        (recur)))))

(def ^:private doubt-ms "How long one server error lasts before it looks permanent." (* 10 60 1000))

(defn- doubtful?
  "Whether this failure is the server error that began at since, for a long time now."
  [status since]
  (boolean (and status (<= 500 status 599) (<= doubt-ms (.toMillis (Duration/between since (Instant/now)))))))

(defn- with-retries
  "Calls request until it returns. A model request changes nothing, so it can be sent
  again. request gets a function to call when the first text of its reply shows."
  [connection {:keys [until observe]} request]
  (loop [failures 0, since nil, same nil]
    (let [shown? (volatile! false)
          reply (try (request #(vreset! shown? true)) (catch ExceptionInfo e e))]
      (if-not (instance? ExceptionInfo reply)
        reply
        (let [wait (or (retry-wait connection until failures (ex-data reply)) (throw reply))
              since (or since (Instant/now))
              status (:status (ex-data reply))
              same (if (and same (= status (:status same))) same {:status status :since (Instant/now)})
              doubt? (and (not (:told? same)) (doubtful? status (:since same)))]
          (when (and observe doubt?)
            (observe {:type :notice
                      :text (str "The provider has answered HTTP " status " for " (quot doubt-ms 60000) " minutes. This may be permanent."
                                 " I go on trying. To end it, stop the turn (Esc in the terminal) and check the model and the provider.")}))
          (when observe
            (observe {:type :retry :shown? @shown? :text (retry-text @shown? wait since reply)}))
          ;; A stop and the end of the time limit both interrupt this thread.
          (sleep-until! (.plusMillis (Instant/now) wait))
          (when observe (observe {:type :status :text "Thinking"}))
          (recur (inc failures) since (cond-> same doubt? (assoc :told? true))))))))

(defn complete
  "Streams one model turn: calls :emit with each piece of text, and returns the
  assistant message. :observe receives changed :usage snapshots per request,
  not increments. Replace prior counts; :input includes reported cache use.
  Missing counters are unknown, not zero. It also receives a :status when the
  first tool call starts, and one more with its :title if that arrives while the
  model still writes the call. :writing tells a few times a second how many :lines of
  code the calls have so far.

  After a failure that can pass, it waits and sends the request again, as often as
  necessary. :observe
  then receives a :retry with :text for the user. With :shown?, a part of the failed
  reply has gone to :emit, and the new reply starts from its beginning. :until, an
  Instant, is the end of unattended work, which gives up when the next try is later.

  The message's metadata holds the turn as the endpoint sent it, with reasoning
  that a tool loop must send back. Only the same protocol, endpoint, and model
  receive it. That reasoning is valid only after the messages that produced it,
  so a caller that changes or removes earlier messages must remove the metadata
  from the assistant messages that follow.

  An image of a message has its :media-type and Base64 :data here.

  With a :deadline, an Instant, the model uses persistent reasoning until then in
  place of an :effort. That needs a connection and model that are `persistent?`.

  :output-limit is the most tokens that the model can write, with its reasoning. The
  error for a reply that needs more has :output-limit? in its data.

  :long-cache? asks the provider to keep the prompt for an hour, where the protocol
  offers that. It is for a chat that often waits longer than some minutes."
  [{:keys [connection model effort deadline emit observe tool long-cache? output-limit] :as request} messages]
  (let [connection (if deadline (:codex connection) (connection-for connection model))
        {:keys [path encode body decode stops]} (adapters (:protocol connection))
        source [(:protocol connection) (:base-url connection) model]
        wire (mapcat (fn [message]
                       (let [native (::native (meta message))]
                         (if (= source (:source native)) (:wire native) (encode message))))
                     messages)
        payload (body {:model model :effort effort :deadline deadline :tool tool :long-cache? long-cache? :output-limit output-limit} wire)]
    (with-retries connection request
      (fn [shown!]
        (let [{:keys [wire] :as turn}
              (with-open [stream (open connection path payload)]
                (let [input (events connection stream (some? deadline))]
                  (decode (if observe (measured-events (:protocol connection) input observe) input)
                          #(when (seq %) (shown!) (emit %)))))
              message (assistant-message stops turn)]
          (cond-> message
            (not= wire (encode message)) (with-meta {::native {:source source :wire wire}})))))))

(defn- cost
  "The cost of one request in millionths of the currency of price, which is for a
  million tokens. The cache costs as much as other input unless price tells more."
  [price {:keys [input output cache-read cache-write cache-write-long]
          :or {output 0 cache-read 0 cache-write 0 cache-write-long 0}}]
  (when (and price input)
    (let [read (:cache-read price (:input price))
          write (:cache-write price (:input price))]
      (long (+ (* (:input price) (max 0 (- input cache-read cache-write)))
               (* read cache-read)
               (* write (- cache-write cache-write-long))
               (* (:cache-write-long price write) cache-write-long)
               (* (:output price) output))))))

(defn completer
  "The :complete function of an agent loop, for one connection and model. It keeps
  the size of its last request in the atom :measured, for `context/capacity`, also of
  one that the provider refused as too long. With a :price, usage events have a :cost."
  [{:keys [meter model measured observe price] :as request}]
  (fn [tool messages]
    (let [size (delay (context/size messages))
          observe (fn [{:keys [type input] :as event}]
                    (when (and measured (= :usage type) (pos-int? input))
                      (swap! measured #(cond-> {:model model :chars @size :tokens input}
                                         (and (= model (:model %)) (:window %)) (assoc :window (:window %)))))
                    (when observe
                      (observe (if-let [cost (when (= :usage type) (cost price event))]
                                 (assoc event :cost cost :priced 1)
                                 event))))]
      (try (activity/during meter :provider #(complete (assoc request :tool tool :observe observe) messages))
           (catch ExceptionInfo e
             (when-let [refused (when measured (:too-long (ex-data e)))]
               (swap! measured context/refused (merge {:model model :chars @size} refused)))
             (throw e))))))
