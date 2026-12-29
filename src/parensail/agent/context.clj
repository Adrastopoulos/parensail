(ns parensail.agent.context
  "How much text one request can have, and what part of a chat it sends."
  (:require [parensail.session.attachment :as attachment]))

(def default-capacity
  "The characters of one request while nothing tells the window of its model."
  81920)

(defn size
  "What messages count in a request, in UTF-16 units."
  [messages]
  (transduce (map (fn [{:keys [content file-preview tool_calls] :as message}]
                    (transduce (map #(count (get-in % [:function :arguments]))) +
                               (+ (count content) (count file-preview) (attachment/cost message))
                               tool_calls)))
             + messages))

(defn long?
  "Whether a history of this size could come near the default capacity."
  [size]
  (> size (quot default-capacity 5)))

(defn capacity
  "The characters that one request to model can have. Its window is in tokens, which
  only the endpoint can count, so measured is an earlier request with its size as
  :chars and the :tokens that the endpoint reported. Without one, a token counts as
  two characters, which is less than text and code have. A fifth of the window stays
  free for the reply, and for text that takes more tokens than the measured request."
  [window model measured]
  (if window
    (let [usable (quot (*' 4 window) 5)
          {:keys [chars tokens]} (if (= model (:model measured)) measured {:chars 2 :tokens 1})]
      (max 1 (quot (*' usable chars) tokens)))
    default-capacity))

(defn view
  "What a request sends of a transcript, whose first message is the system prompt.
  After a cut, one message with :text stands for the first :through messages behind
  the system prompt. Until the next cut, each view starts with the whole earlier one,
  so that the provider can use its cache."
  [messages {:keys [through plain text]}]
  (if-not text
    messages
    (let [start (inc through)
          ;; Private reasoning is valid only behind the messages that produced it.
          plain (min (inc plain) (count messages))]
      (-> [(first messages) {:role "user" :content text}]
          (into (map #(with-meta % nil)) (subvec messages start plain))
          (into (subvec messages plain))))))
