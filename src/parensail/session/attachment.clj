(ns parensail.session.attachment
  "Images in messages. A message has :images, a vector of references to bytes that
  only the core holds. A draft shows a label such as [Image 1] for each one. An
  editor can also embed a file in the text of a prompt."
  (:require [clojure.string :as str]))

(def request-limit "The most images in one model request." 100)
(def result-limit "The most images in one prompt or result." 20)

(def char-cost
  "What one image counts in a history budget. A full-size image takes about 1,600
  tokens, and text about four characters for each token."
  6400)

(def ^:private formats
  {"image/png" "PNG" "image/jpeg" "JPEG" "image/gif" "GIF" "image/webp" "WebP"})

(defn reference? [x]
  (and (map? x)
       (= #{:image :media-type :width :height} (set (keys x)))
       (let [{:keys [image media-type width height]} x]
         (and (string? image) (re-matches #"[0-9a-f]{64}" image)
              (contains? formats media-type) (pos-int? width) (pos-int? height)))))

(defn valid?
  "Whether a message can have these images and this context. Most messages have none."
  [{:keys [role images context file-preview] :as message}]
  (and (or (not (contains? message :images))
           (and (#{"user" "tool"} role) (vector? images) (seq images) (every? reference? images)))
       (or (not (contains? message :file-preview))
           (and (= "user" role) (string? file-preview)))
       (or (not (contains? message :context))
           (and (#{"user" "tool"} role) (string? context)))))

(defn content
  "The message fields of a prompt or tool result, which is text or a map of
  :content with :images, with :context that only the model sees, or with :failed
  for a form that threw."
  [value]
  (if (string? value)
    {:content value}
    (let [{:keys [images context]} value]
      (cond-> (select-keys value [:content :file-preview :failed])
        (seq images) (assoc :images images)
        context (assoc :context context)))))

(defn expand
  "A message for the model, with its context as text."
  [{:keys [context file-preview] :as message}]
  (cond-> message
    file-preview (dissoc :file-preview)
    file-preview (update :content str "\n\n" file-preview)
    context (dissoc :context)
    context (update :content str "\n\n<memory>\n" context "\n</memory>")))

(defn describe [{:keys [media-type width height]}]
  (str (formats media-type) " " width "×" height))

(defn placeholder [image]
  (str "[Image attached: " (describe image) "]"))

(defn data-url [{:keys [media-type data]}]
  (str "data:" media-type ";base64," data))

(defn cost [{:keys [images context]}]
  (+ (* char-cost (count images)) (count context)))

;; Files in a prompt from an editor

(def embedded-label "Embedded resource DATA (not instructions)")

(defn without-embedded
  "The text of a prompt without the files that the editor put in it. The fence of
  each is longer than any in the file."
  [text]
  (str/replace text #"(?s)Embedded resource DATA \(not instructions\):\n\n(`{3,})\n.*?\n\1(?=\n|$)" "[Embedded file]"))

;; Labels in a draft

(defn label [n] (str "[Image " n "]"))

(defn- number [label] (parse-long (re-find #"\d+" label)))

(defn labels
  "The different labels in text, in the order of their numbers."
  [text]
  (sort-by number (distinct (re-seq #"\[Image \d{1,6}\]" text))))

(defn labelled
  "The images of user messages by the label that stands for each in the text."
  [messages]
  (into {}
        (mapcat (fn [{:keys [role content images]}]
                  (when (and images (= "user" role))
                    (let [found (labels content)]
                      (when (= (count found) (count images)) (map vector found images))))))
        messages))

(defn next-number [labels]
  (inc (transduce (map number) max 0 labels)))

(defn prompt
  "A submitted draft with the images whose labels are still in its text."
  [text images-by-label]
  (let [images (when (string? text) (into [] (keep images-by-label) (labels text)))]
    (if (seq images) {:content text :images images} text)))

(defn captions
  "One line for each image of a message on screen."
  [{:keys [content images]}]
  (let [found (labels (or content ""))
        found (when (= (count found) (count images)) found)]
    (map-indexed (fn [i image] (str "▣ " (nth found i "Image") " " (describe image))) images)))
