(ns parensail.provider.openai-chat
  "OpenAI Chat Completions, whose message shape is also the session history."
  (:require [clojure.string :as str]))

(defn- encode [message]
  [(select-keys message [:role :content :tool_calls :tool_call_id])])

(defn- body [{:keys [model effort tool]} messages]
  (cond-> {:model model :stream true :messages messages
           :tools [{:type "function" :function tool}]}
    effort (assoc :reasoning_effort effort)))

(defn- call-parts [event]
  (for [{:keys [index function]} (:tool_calls (:delta (first (:choices event))))]
    {:index index :name (:name function) :arguments (:arguments function)}))

(defn- merge-call [calls {:keys [index id function extra_content]}]
  ;; Providers may interleave argument fragments for several calls.
  (update calls index
          (fn [call]
            (cond-> (or call {:arguments []})
              (seq id) (assoc :id id)
              (seq (:name function)) (assoc :name (:name function))
              (:arguments function) (update :arguments conj (:arguments function))
              extra_content (assoc :extra_content extra_content)))))

(defn- step [emit state event]
  (let [{:keys [delta finish_reason]} (first (:choices event))
        {:keys [content refusal tool_calls reasoning_content reasoning_details]} delta
        text (or (not-empty content) refusal)]
    (emit text)
    (cond-> (update state :calls #(reduce merge-call % tool_calls))
      text (update :text conj text)
      reasoning_content (update :reasoning conj reasoning_content)
      reasoning_details (update :details into reasoning_details)
      finish_reason (assoc :stop finish_reason))))

(defn- wire-call [{:keys [id name arguments extra_content]}]
  (cond-> {:id id :type "function" :function {:name name :arguments arguments}}
    extra_content (assoc :extra_content extra_content)))

(defn- decode [events emit]
  (let [{:keys [stop text calls reasoning details]}
        (reduce (partial step emit)
                {:text [] :calls (sorted-map) :reasoning [] :details []}
                events)
        text (str/join text)
        calls (mapv #(update % :arguments str/join) (vals calls))]
    {:stop stop
     :text text
     :calls calls
     ;; These extensions must come back in a tool loop: DeepSeek requires
     ;; reasoning_content, OpenRouter reasoning_details, and Gemini extra_content.
     :wire [(cond-> {:role "assistant" :content text}
              (seq calls) (assoc :tool_calls (mapv wire-call calls))
              (seq reasoning) (assoc :reasoning_content (str/join reasoning))
              (seq details) (assoc :reasoning_details details))]}))

(def adapter
  {:path "/chat/completions"
   :headers (fn [api-key] (when api-key {"Authorization" (str "Bearer " api-key)}))
   :encode encode
   :body body
   :decode decode
   :call-parts call-parts
   ;; Some endpoints finish a turn that has tool calls with "stop".
   :stops {:text #{"stop"} :calls #{"tool_calls" "stop"}}})
