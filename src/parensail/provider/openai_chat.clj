(ns parensail.provider.openai-chat
  "OpenAI Chat Completions, whose message shape is also the session history."
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]))

(defn- parts [text images]
  (into (if (str/blank? text) [] [{:type "text" :text text}])
        (map (fn [image] {:type "image_url" :image_url {:url (attachment/data-url image)}}))
        images))

(defn- encode [{:keys [role content images tool_call_id] :as message}]
  (let [wire (select-keys message [:role :content :tool_calls :tool_call_id])]
    (cond
      (not images) [wire]
      ;; Most endpoints accept only text in a tool message.
      (= "tool" role) [wire (with-meta {:role "user" :content (parts (str "Images from tool call " tool_call_id ":") images)}
                              {::after-results true})]
      :else [(assoc wire :content (parts content images))])))

(defn- after-results
  "Moves the images of tool calls behind all results of their round, because
  nothing may come between those."
  [messages]
  (loop [placed [], waiting [], [message & more :as left] messages]
    (cond
      (empty? left) (into placed waiting)
      (::after-results (meta message)) (recur placed (conj waiting message) more)
      (= "tool" (:role message)) (recur (conj placed message) waiting more)
      :else (recur (conj (into placed waiting) message) [] more))))

(defn- body [{:keys [model effort tool output-limit]} messages]
  (cond-> {:model model :stream true :messages (after-results messages)
           :tools [{:type "function" :function tool}]}
    effort (assoc :reasoning_effort effort)
    ;; OpenAI has a newer name, but other servers know only this one.
    output-limit (assoc :max_tokens output-limit)))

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
   :counters {:input [:prompt_tokens] :output [:completion_tokens]
              :cache-read [:prompt_tokens_details :cached_tokens] :cache-write [:prompt_tokens_details :cache_write_tokens]}
   ;; Some endpoints finish a turn that has tool calls with "stop".
   :stops {:text #{"stop"} :calls #{"tool_calls" "stop"}}})
