(ns parensail.protocol.a2a.peers
  "Where the open chats of this computer listen, and who may send to them. Each
  open chat has a private file with its address and its secret. From the secret
  every other chat makes a token that names it as the sender. A program that is
  not Parensail has a directory of its own beside these files, and finds there
  the address of each chat with its own token."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform :as platform]
            [parensail.workspace.process :as process]
            [parensail.session.history :as history])
  (:import [java.io File IOException]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest SecureRandom]
           [java.time Duration]
           [java.util Base64]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

(defn- utf-8 ^bytes [^String text] (.getBytes text StandardCharsets/UTF_8))

(defn- base64 [^bytes data] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) data))

(defn secret [] (base64 (let [data (byte-array 32)] (.nextBytes (SecureRandom.) data) data)))

(defn token
  "What a caller shows to the chat with this secret."
  [secret caller]
  (let [mac (doto (Mac/getInstance "HmacSHA256") (.init (SecretKeySpec. (utf-8 secret) "HmacSHA256")))]
    (str caller "." (base64 (.doFinal mac (utf-8 caller))))))

(defn caller
  "Who shows this token, or nil if the chat with this secret did not give it."
  [secret shown]
  (when-let [[_ name] (re-matches #"([A-Za-z0-9_-]{1,64})\.[A-Za-z0-9_-]+" (str shown))]
    (when (MessageDigest/isEqual (utf-8 (token secret name)) (utf-8 shown)) name)))

;; The name has a character that no folder of a program can have, so no program gets
;; this token. It is only for the core that shows all chats to the person.
(def ^:private person-name "/person")

(defn person?
  "Whether the screen of all chats shows this token."
  [secret shown]
  (MessageDigest/isEqual (utf-8 (token secret person-name)) (utf-8 (str shown))))

(defn- directory ^File [settings] (io/file (history/shared-directory settings) "peers"))

(defn- programs [settings]
  (filter #(and (.isDirectory ^File %) (re-matches #"[A-Za-z0-9_-]{1,64}" (File/.getName %))) (.listFiles (directory settings))))

(defn- write! [dir id value]
  (history/write-private! dir (str id ".json") (utf-8 (json/write-str value))))

(defn publish! [settings {:keys [id url secret workspace]}]
  (history/shared-directory! settings)
  (let [pid (.pid (ProcessHandle/current))]
    (write! (directory settings) id {:id id :url url :secret secret :workspace workspace :pid pid :started (platform/started pid)}))
  (doseq [^File program (programs settings)]
    (write! program id {:id id :url url :token (token secret (.getName program)) :workspace workspace})))

(defn withdraw! [settings id]
  (doseq [dir (cons (directory settings) (programs settings))] (io/delete-file (io/file dir (str id ".json")) true)))

(defn open-chats
  "The chats that are open now, except one."
  [settings id]
  (for [^File file (.listFiles (directory settings))
        :when (str/ends-with? (.getName file) ".json")
        :let [{:keys [pid started] :as peer} (try (json/read-str (slurp file) :key-fn keyword) (catch Exception _ nil))]
        ;; A crash leaves the file, and another process can get the number.
        :when (and (:id peer) (not= id (:id peer)) (process/runs? pid started))]
    peer))

(defn find-chat
  "The open chat with this ID, with the token of the chat that calls it."
  [settings from id]
  (when-let [peer (some #(when (= id (:id %)) %) (open-chats settings from))]
    (assoc peer :token (token (:secret peer) from))))

(defn- ask
  "What an open chat says of itself. One that hangs does not answer, and one of an
  older release does not know the question."
  [^HttpClient client {:keys [id url secret workspace]}]
  (merge {:id id :workspace workspace}
         (try
           (let [request (-> (HttpRequest/newBuilder (URI/create (str url "status")))
                             (.header "Authorization" (str "Bearer " (token secret "status")))
                             (.timeout (Duration/ofSeconds 5)) .build)
                 response (.send client request (HttpResponse$BodyHandlers/ofString))]
             (if (= 200 (.statusCode response)) (json/read-str (.body response) :key-fn keyword) {:state "unknown"}))
           (catch IOException _ {:state "silent"}))))

(defn- as-person
  "Asks an open chat for the person. Returns its answer, or :closed or :older."
  [{:keys [only-workspace] :as settings} id method path body]
  (if-let [{:keys [url secret]} (some #(when (and (= id (:id %)) (or (nil? only-workspace) (= only-workspace (:workspace %)))) %)
                                      (open-chats settings nil))]
    (try
      (with-open [client (HttpClient/newHttpClient)]
        (let [request (-> (HttpRequest/newBuilder (URI/create (str url path)))
                          (.header "Authorization" (str "Bearer " (token secret person-name)))
                          (.header "Content-Type" "application/json")
                          (.timeout (Duration/ofSeconds (if (= "view" (:op body)) 25 5)))
                          (.method method (HttpRequest$BodyPublishers/ofString (if body (json/write-str body) ""))) .build)
              response (.send client request (HttpResponse$BodyHandlers/ofString))]
          (if (= 200 (.statusCode response)) (json/read-str (.body response) :key-fn keyword) :older)))
      (catch IOException _ :closed))
    :closed))

(defn desktop!
  "Sends one operator request. An unknown effect is never sent again."
  [settings id op fields]
  (as-person settings id "POST" "desktop" (assoc fields :chat id :op op)))

(defn question
  "What an open chat asks the person now: :id, the whole :text and its :folder. An empty
  map if it asks nothing."
  [settings id]
  (as-person settings id "GET" "question" nil))

(defn answer!
  "Allows the request of a chat once, or refuses it. Returns whether it was still open."
  [settings id question-id allow?]
  (true? (:done (let [answer (as-person settings id "POST" "answer" {:id question-id :allow (true? allow?)})] (when (map? answer) answer)))))

(defn conditions
  "What each open chat of this computer does now, or only each one of a workspace, which
  is a canonical path. Chats of other workspaces are not asked."
  ([settings] (conditions settings nil))
  ([settings workspace]
   (let [chats (cond->> (open-chats settings nil) workspace (filter #(= workspace (:workspace %))))]
     (with-open [client (HttpClient/newHttpClient)]
       ;; At the same time, because one that hangs keeps the others waiting.
       (mapv deref (mapv #(future (ask client %)) chats))))))
