(ns parensail.provider.openai-responses
  "OpenAI Responses, used without stored responses."
  (:require [clojure.string :as str]
            [parensail.attachment :as attachment]))

(defn- input [{:keys [content images]}]
  (if images
    (into (if (str/blank? content) [] [{:type "input_text" :text content}])
          (map (fn [image] {:type "input_image" :image_url (attachment/data-url image)}))
          images)
    content))

(defn- encode [{:keys [role content images tool_calls tool_call_id] :as message}]
  (if (= "tool" role)
    [{:type "function_call_output" :call_id tool_call_id :output (input message)}]
    (cond->> (for [{:keys [id function]} tool_calls]
               {:type "function_call" :call_id id
                :name (:name function) :arguments (:arguments function)})
      (or images (seq content)) (cons {:role role :content (input message)}))))

(defn- body [{:keys [model effort tool]} items]
  ;; With store false, reasoning items hold their encrypted content, and the
  ;; next request sends them back.
  (cond-> {:model model :stream true :store false :input items
           :tools [(assoc tool :type "function" :strict true)]}
    effort (assoc :reasoning {:effort effort})))

(defn- call-parts [{:keys [type delta output_index item]}]
  (case type
    "response.output_item.added" (when (= "function_call" (:type item))
                                   [{:index output_index :name (:name item) :arguments (:arguments item)}])
    "response.function_call_arguments.delta" [{:index output_index :arguments delta}]
    nil))

(defn- step [emit state {:keys [type delta output_index item response]}]
  (case type
    ("response.output_text.delta" "response.refusal.delta") (do (emit delta) state)
    "response.output_item.done" (assoc-in state [:items output_index] item)
    "response.completed" (reduced (assoc state :stop "completed"))
    "response.incomplete" (reduced (assoc state :stop (get-in response [:incomplete_details :reason]
                                                              "incomplete")))
    state))

(defn- decode [events emit]
  (let [{:keys [stop items]} (reduce (partial step emit) {:items (sorted-map)} events)
        {:strs [message function_call]} (group-by :type (vals items))]
    {:stop stop
     :text (str/join (map #(or (:text %) (:refusal %)) (mapcat :content message)))
     :calls (map (fn [{:keys [call_id name arguments]}]
                   {:id call_id :name name :arguments arguments})
                 function_call)
     :wire (vec (vals items))}))

(def adapter
  {:path "/responses"
   :headers (fn [api-key] (when api-key {"Authorization" (str "Bearer " api-key)}))
   :encode encode
   :body body
   :decode decode
   :call-parts call-parts
   :stops {:text #{"completed"} :calls #{"completed"}}})
