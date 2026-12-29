(ns parensail.agent.context
  "How much text one request can have, and what part of a chat it sends."
  (:require [parensail.session.attachment :as attachment]))

(def assumed-window
  "The tokens that a model gets while nothing tells its window. A smaller window shows
  itself with a refusal, and a larger one never does."
  128000)

(defn size
  "What messages count in a request, in UTF-16 units."
  [messages]
  (transduce (map (fn [{:keys [content file-preview tool_calls] :as message}]
                    (transduce (map #(count (get-in % [:function :arguments]))) +
                               (+ (count content) (count file-preview) (attachment/cost message))
                               tool_calls)))
             + messages))

(defn long?
  "Whether a history of this size could come near the window of a small model."
  [size]
  (> size 16384))

(defn capacity
  "The characters that one request to model can have. Its window is in tokens, which
  only the endpoint can count, so measured is an earlier request with its size as
  :chars and the :tokens that the endpoint reported. Without one, a token counts as
  two characters, which is less than text and code have. A fifth of the window stays
  free for the reply, and for text that takes more tokens than the measured request.
  After a refusal, measured also has the :window that `refused` found."
  [window model measured]
  (let [{:keys [chars tokens] learned :window} (when (= model (:model measured)) measured)
        window (if (and window learned) (min window learned) (or window learned assumed-window))
        [chars tokens] (if tokens [chars tokens] [2 1])]
    (max 1 (quot (*' 4 window chars) (*' 5 tokens)))))

(defn refused
  "The next measured after an endpoint refused a request as too long. If it did not
  name its :tokens and the :window, the size of this request is the window from now on."
  [measured {:keys [model chars window] :as request}]
  (if window
    request
    (let [known (when (and (= model (:model measured)) (:tokens measured)) measured)
          tokens (max 1 (if known (quot (*' chars (:tokens known)) (max 1 (:chars known))) (quot chars 4)))]
      (assoc request :tokens tokens :window (min tokens (:window known tokens))))))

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
