(ns parensail.provider.anthropic-messages
  "Anthropic Messages, where a message is a list of content blocks."
  (:require [clojure.data.json :as json]
            [clojure.set :as set]
            [clojure.string :as str]))

(defn- tool-id [id]
  ;; Other protocols allow characters that this one rejects, such as "repl:0".
  (some-> id (str/replace #"[^a-zA-Z0-9_-]" "_")))

(defn- tool-input [arguments]
  ;; The input must be an object, even for a call with invalid arguments.
  (let [input (try (json/read-str arguments :extra-data-fn json/on-extra-throw)
                   (catch Exception _ nil))]
    (if (map? input) input {"INVALID_JSON" arguments})))

(defn- blocks [{:keys [content images]}]
  (into (if (str/blank? content) [] [{:type "text" :text content}])
        (map (fn [{:keys [media-type data]}]
               {:type "image" :source {:type "base64" :media_type media-type :data data}}))
        images))

(defn- encode [{:keys [role content images tool_calls tool_call_id failed] :as message}]
  (if (= "tool" role)
    [{:role "user"
      :content [(cond-> {:type "tool_result" :tool_use_id (tool-id tool_call_id)
                         :content (if images (blocks message) content)}
                  failed (assoc :is_error true))]}]
    [{:role role
      :content (into (blocks message)
                     (map (fn [{:keys [id function]}]
                            {:type "tool_use" :id (tool-id id) :name (:name function)
                             :input (tool-input (:arguments function))}))
                     tool_calls)}]))

(defn- body [{:keys [model effort tool long-cache? output-limit]} messages]
  (let [{system true turns false} (group-by #(= "system" (:role %))
                                            (filter (comp seq :content) messages))]
    (cond-> {:model model
             :stream true
             ;; This field is required. Every current Claude model allows 64,000.
             :max_tokens (or output-limit 64000)
             ;; The endpoint caches a prompt only on request.
             :cache_control (cond-> {:type "ephemeral"} long-cache? (assoc :ttl "1h"))
             ;; Else the endpoint keeps the code of a call back until it is complete.
             :tools [(assoc (set/rename-keys tool {:parameters :input_schema}) :eager_input_streaming true)]
             ;; The results of parallel calls must be in one message.
             :messages (mapv (fn [turn]
                               {:role (:role (first turn))
                                :content (into [] (mapcat :content) turn)})
                             (partition-by :role turns))}
      system (assoc :system (into [] (mapcat :content) system))
      effort (assoc :output_config {:effort effort}))))

(defn- call-parts [{:keys [type index content_block delta]}]
  (case type
    "content_block_start" (when (= "tool_use" (:type content_block))
                            [{:index index :name (:name content_block)}])
    "content_block_delta" (when-let [json (:partial_json delta)]
                            [{:index index :arguments json}])
    nil))

(defn- add-delta [parts delta]
  (merge-with into parts
              (update-vals (select-keys delta [:text :thinking :signature :partial_json]) vector)))

(defn- step [emit state {:keys [type index content_block delta]}]
  (case type
    "content_block_start" (do (emit (:text content_block))
                              (assoc-in state [:blocks index :block] content_block))
    "content_block_delta" (do (emit (:text delta))
                              (update-in state [:blocks index :parts] add-delta delta))
    "message_delta" (cond-> state (:stop_reason delta) (assoc :stop (:stop_reason delta)))
    "message_stop" (reduced state)
    state))

(defn- finish-block [{:keys [block parts]}]
  (let [{:keys [partial_json] :as fields} (update-vals parts str/join)
        block (merge-with str block (dissoc fields :partial_json))]
    (if (= "tool_use" (:type block))
      (cond-> (update block :id tool-id)
        (seq partial_json) (assoc :input (tool-input partial_json)))
      block)))

(defn- decode [events emit]
  (let [{:keys [stop blocks]} (reduce (partial step emit) {:blocks (sorted-map)} events)
        blocks (map finish-block (vals blocks))
        {:strs [text tool_use]} (group-by :type blocks)]
    {:stop stop
     :text (str/join (map :text text))
     :calls (map (fn [{:keys [id name input]}]
                   {:id id :name name :arguments (json/write-str input)})
                 tool_use)
     ;; Thinking blocks must come back unchanged, but empty text is rejected.
     :wire [{:role "assistant" :content (into [] (remove (comp #{""} :text)) blocks)}]}))

(def adapter
  {:path "/messages"
   :headers (fn [api-key] (cond-> {"anthropic-version" "2023-06-01"}
                            api-key (assoc "x-api-key" api-key)))
   :encode encode
   :body body
   :decode decode
   :call-parts call-parts
   :counters {:input [:input_tokens] :output [:output_tokens]
              :cache-read [:cache_read_input_tokens] :cache-write [:cache_creation_input_tokens]
              :cache-write-long [:cache_creation :ephemeral_1h_input_tokens]}
   ;; The input is only what the cache did not have.
   :cache-apart? true
   :stops {:text #{"end_turn"} :calls #{"tool_use"}}})
